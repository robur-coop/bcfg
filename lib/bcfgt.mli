(** [bcfgt] reads and writes OCaml values from and to [bcfg] configurations.

    A value of type ['a t] is a {b codec}: one value that knows how to {!decode}
    a [bcfg] document into an ['a] and how to {!encode} an ['a] back into a
    [bcfg] document. You describe your configuration once, and you get the
    reader and the writer at the same time. The API is directly inspired by
    {{:https://github.com/dbuenzli/jsont}jsont}, transposed to a format which
    has directives instead of objects and no primitive types at all.

    {1 The shape of a configuration.}

    A [bcfg] document is a list of directives. A directive has a name, a list of
    parameters and a list of children (which are directives again). That is all
    there is, and values are always strings: it is up to the codec to say that
    this string is a number, a boolean or a path.

    Only two places carry a value, and they map to the two kinds of codecs:
    - a {b positional parameter}, which sits next to the name of the directive,
      is read with {!req} (or {!flag} when the parameter is a marker rather than
      a value);
    - a {b named sub-directive}, which is a child whose name acts as a field
      name, is read with {!field} or {!opt}.

    {1 A complete example.}

    The distribution ships an [example/] directory with a configuration file and
    the program below. The file describes services to be started by a
    hypothetical daemon:

    {@bcfg[
    default www.example.org

    service www.example.org public {
      memory 128
      weight 1.5
      log debug
      listen 80
      listen 443
      upstream {
        kind tcp
        host 10.0.0.2
        port 8080
      }
      tls {
        certificate /etc/ssl/www.example.org.pem
        key /etc/ssl/www.example.org.key
      }
    }

    service git.example.org internal {
      memory 256
      weight 1.
      log info
      listen 22
      upstream {
        kind unix
        path /run/git.sock
      }
    }
    ]}

    Here are the OCaml values we would like to manipulate:

    {[
    type level = Quiet | Info | Debug
    type tcp = { host : string; port : int }
    type upstream = Tcp of tcp | Unix of string
    type tls = { certificate : string; key : string option }

    type service = {
      hostname : string;
      public : bool;
      internal : bool;
      memory : int; (* in bytes *)
      weight : float;
      log : level;
      listen : int list;
      upstream : upstream;
      tls : tls option;
    }
    ]}

    And here is the codec. Note how it is read top-down like the configuration
    file itself: a directive named ["service"], one positional parameter, two
    markers, then the fields.

    {[
    let level =
      Bcfgt.enum [ ("quiet", Quiet); ("info", Info); ("debug", Debug) ]

    let mebibytes =
      let dec mb = mb * 1024 * 1024 in
      let enc bytes = bytes / (1024 * 1024) in
      Bcfgt.map ~dec ~enc Bcfgt.int

    let tls =
      let open Bcfgt in
      directive ~name:"tls" (fun certificate key -> { certificate; key })
      |> field "certificate" string (fun t -> t.certificate)
      |> opt "key" string ~get:(fun t -> t.key)
      |> uniq

    let upstream =
      let open Bcfgt in
      cases ~tag:"kind" string
        [
          case "tcp"
            (directive (fun host port -> { host; port })
            |> field "host" string (fun t -> t.host)
            |> field "port" int (fun t -> t.port))
            ~inject:(fun tcp -> Tcp tcp)
            ~project:(function Tcp tcp -> Some tcp | _ -> None);
          case "unix"
            (directive Fun.id |> field "path" string Fun.id)
            ~inject:(fun path -> Unix path)
            ~project:(function Unix path -> Some path | _ -> None);
        ]

    let service =
      let open Bcfgt in
      let fn hostname public internal memory weight log listen upstream tls =
        {
          hostname;
          public;
          internal;
          memory;
          weight;
          log;
          listen;
          upstream;
          tls;
        }
      in
      directive ~name:"service" fn
      |> req string (fun t -> t.hostname)
      |> flag "public" (fun t -> t.public)
      |> flag "internal" (fun t -> t.internal)
      |> field "memory" mebibytes (fun t -> t.memory)
      |> field "weight" float (fun t -> t.weight)
      |> field "log" level (fun t -> t.log)
      |> field "listen" (list int) (fun t -> t.listen)
      |> field "upstream" upstream (fun t -> t.upstream)
      |> opt "tls" tls ~get:(fun t -> t.tls)
      |> some
    ]}

    [service] has type [service list Bcfgt.t] because of {!some}: it describes
    {i every} top-level directive named ["service"]. Reading the file is then:

    {[
    let ( let* ) = Result.bind

    let load filename =
      let ic = open_in_bin filename in
      let finally () = close_in ic in
      Fun.protect ~finally @@ fun () ->
      let* cfg =
        Result.map_error
          (fun err -> `Msg (Format.asprintf "%a" Bcfg.pp_error_for_human err))
          (Bcfg.parser (Lexing.from_channel ic))
      in
      Bcfgt.decode service cfg
    ]}

    and writing it back uses the very same value:

    {[
    let save filename services =
      let oc = open_out_bin filename in
      let finally () = close_out oc in
      Fun.protect ~finally @@ fun () ->
      Bcfgt.encode service services
      |> Bcfg.emitter
      |> Seq.iter (output_string oc)
    ]}

    {2 The order of the declarations matters.}

    The values collected by {!req}, {!flag}, {!field} and {!opt} are applied,
    {b in the order in which they are declared}, to the function given to
    {!val:directive}. The order in the {i file} does not matter (a configuration
    file is not a positional format, except for the parameters of a directive),
    but the order in the {i codec} must match the arguments of your constructor.
    The type-checker catches most mistakes here, but not when two consecutive
    fields have the same type.

    {2 What you get when things go wrong.}

    Decoding returns a [`Msg] error which carries the path of the faulty
    directive rather than a line number (the parsed tree has no location). If
    the file above said [port http] instead of [port 8080], [decode service]
    would return:

    {[
    Error
      (`Msg "service > #0 > upstream > port: \"http\" is not a valid integer")
    ]}

    Here ["service"] is the top-level directive being decoded, [#0] is the index
    of the offending directive in the list, and the rest is the path down to the
    field. Encoding, on the other hand, never fails: it raises
    [Invalid_argument] only when the codec itself is inconsistent (a top-level
    directive without a name, a {!cases} value matching no case, ...), which is
    a programming error, not a user error. *)

type 'a t
(** The type of codecs for values of type ['a]. *)

type ('r, 'fn) directive
(** A record codec under construction, building a value of type ['r] with the
    constructor ['fn]. *)

type error = [ `Msg of string ]

(** {1 Scalars.}

    A scalar reads a single word: either a positional parameter (see {!req}) or
    the first parameter of a named sub-directive (see {!field}). [bcfg] has no
    primitive types, so a scalar is really a string plus a convention on how to
    read it. *)

val string : string t
(** The identity codec. It accepts anything, including a word that is not valid
    UTF-8 (such a word is quoted when it is written back). *)

val int : int t
(** Decoded with [int_of_string_opt], which accepts the usual OCaml syntaxes
    ([42], [-1], [0x2a], [1_000]) and fails otherwise. *)

val bool : bool t
(** Decoded with [bool_of_string_opt]: only ["true"] and ["false"]. If your
    users expect ["yes"] and ["no"], use {!enum}; if the value is a marker which
    is either present or absent, use {!flag}. *)

val float : float t
(** Decoded with [float_of_string_opt]. *)

val map : dec:('a -> 'b) -> enc:('b -> 'a) -> 'a t -> 'b t
(** [map ~dec ~enc t] transforms the codec [t] with [dec] (when decoding) and
    [enc] (when encoding). It is the way to reuse an existing codec for a
    slightly different type, for instance to convert units:

    {[
    let mebibytes =
      let dec mb = mb * 1024 * 1024 in
      let enc bytes = bytes / (1024 * 1024) in
      Bcfgt.map ~dec ~enc Bcfgt.int
    ]}

    [dec] must be total: it has no way to report a failure. When the conversion
    can be rejected, express the constraint with {!enum} or with a stricter
    scalar. *)

val enum : (string * 'a) list -> 'a t
(** [enum cases] is a scalar codec mapping each string to its associated value
    and back:

    {[
    let level =
      Bcfgt.enum [ ("quiet", Quiet); ("info", Info); ("debug", Debug) ]
    ]}

    Decoding a word which is not in [cases] fails with an error message listing
    the accepted values. Encoding a value which is not in [cases] raises
    [Invalid_argument]; values are compared with structural equality. *)

(** {1 Cardinality.}

    These combinators say {i how many} directives are expected. They are meant
    to be used as the type of a {!val:field} (or at the top-level, see
    {!decode}), not as the type of a positional parameter, with one exception
    mentioned in {!req}. *)

val list : 'a t -> 'a list t
(** [list t], used as a {!field} type, collects every sub-directive of that name
    (zero or more). This is how a repeated directive is read:

    {@bcfg[
    listen 80
    listen 443
    ]}

    is decoded by [field "listen" (list int)] into [[ 80; 443 ]]. An empty list
    is legal and, on encoding, produces no directive at all. *)

val option : 'a t -> 'a option t
(** [option t], used as a {!field} type, makes the field optional (zero or one).
    [field "key" (option string) get] and [opt "key" string ~get] are the same
    thing; {!opt} is usually more readable. *)

(** {1 Records (directives).}

    A record codec describes one directive: its name, its positional parameters
    and its named children. It is built by piping the declarations into
    {!val:directive} and closed with {!uniq} (exactly one such directive) or
    {!some} (a list of them). *)

val directive :
  ?name:string -> ?documentation:string -> 'fn -> ('a, 'fn) directive
(** [directive ?name fn] starts a record codec applying the collected values to
    [fn]. The parameters and fields must be declared in the same order as the
    arguments of [fn].

    [name], when given, is the directive keyword. It is used to select the
    directives when decoding at the top-level, and as the keyword when encoding
    at the top-level. It is {b not} used when the codec is the type of a
    {!field}: there the field name wins, which is what lets you reuse a codec
    under another name.

    A codec without a [name] can only be used inside another one (as a field
    type or as the payload of a {!val:case}), or at the top-level of a document
    which contains exactly one directive. *)

val req :
  ?pos:int ->
  ?documentation:string ->
  'a t ->
  ('r -> 'a) ->
  ('r, 'a -> 'v) directive ->
  ('r, 'v) directive
(** [req ?pos t get d] adds a positional parameter decoded with [t]. [pos] is
    its index (defaulting to the number of parameters declared so far), and
    [get] projects it back when encoding. For

    {@bcfg[
    service www.example.org public {
      ...
    }
    ]}

    [req string (fun t -> t.hostname)] reads ["www.example.org"]. Indices count
    the parameters which are {i not} declared as a {!flag}, so a marker may
    appear anywhere without shifting them.

    A missing parameter is an error, unless the codec is an {!option}:
    [req (option int) get] reads a trailing parameter which may be absent. *)

val field :
  string ->
  ?documentation:string ->
  'a t ->
  ('r -> 'a) ->
  ('r, 'a -> 'v) directive ->
  ('r, 'v) directive
(** [field name t get d] adds a required sub-directive named [name] decoded with
    [t]. Depending on [t], a field reads:
    - a scalar, from the first parameter of the sub-directive
      ([field "port" int]);
    - a nested record, from its children ([field "tls" tls_codec]);
    - a repetition, when [t] is a {!list};
    - nothing at all, when [t] is an {!option} and the sub-directive is absent.

    Otherwise, the sub-directive must appear exactly once: zero occurrence and
    two occurrences are both errors. *)

val opt :
  string ->
  ?documentation:string ->
  'a t ->
  ?get:('r -> 'a option) ->
  ('r, 'a option -> 'v) directive ->
  ('r, 'v) directive
(** [opt name t d] adds an optional sub-directive named [name]. On encoding,
    [get] returning [None] emits no directive. *)

val flag :
  string ->
  ?documentation:string ->
  ('r -> bool) ->
  ('r, bool -> 'v) directive ->
  ('r, 'v) directive
(** [flag name get d] adds a boolean parameter that is [true] iff the token
    [name] appears among the directive's positional parameters, regardless of
    its position. Unlike {!req}, it does not occupy a positional slot:
    parameters declared with {!req} are indexed over the remaining (non-flag)
    tokens, so both [service www.example.org public] and
    [service public www.example.org] decode identically. On encoding, [name] is
    appended to the parameters when [get] returns [true].

    The marker is matched literally: a positional parameter whose value happens
    to equal [name] is treated as the flag. *)

val some : ('a, 'a) directive -> 'a list t
(** [some d] is the codec of a (possibly empty) list of [d] directives. At the
    top-level, it selects every directive whose name is the [name] given to
    {!val:directive}, and ignores the others. This is what you want for a
    configuration which describes several things of the same kind. *)

val uniq : ('a, 'a) directive -> 'a t
(** [uniq d] is the codec of exactly one [d] directive. It can also be used as a
    {!field} type for nested records. *)

(** {1 Sum types.}

    Like [jsont]'s case objects, a value can be decoded into an OCaml variant
    chosen from the value of a {b tag field}. The tag is a child directive, not
    a parameter. For example, with

    {@bcfg[
    upstream {
      kind tcp
      host 10.0.0.2
      port 8080
    }
    ]}

    and

    {[
    type upstream = Tcp of tcp | Unix of string

    let upstream =
      cases ~tag:"kind" string
        [
          case "tcp"
            (directive (fun host port -> { host; port })
            |> field "host" string (fun t -> t.host)
            |> field "port" int (fun t -> t.port))
            ~inject:(fun tcp -> Tcp tcp)
            ~project:(function Tcp tcp -> Some tcp | _ -> None);
          case "unix"
            (directive Fun.id |> field "path" string Fun.id)
            ~inject:(fun path -> Unix path)
            ~project:(function Unix path -> Some path | _ -> None);
        ]
    ]}

    the field (here [kind]) is read from, and on encoding prepended to, the
    directive's children; the payload codec does not need to declare it. *)

type ('a, 'tag) case
(** A single case of a sum type ['a], selected by a ['tag] value. *)

val case :
  'tag ->
  ('v, 'v) directive ->
  inject:('v -> 'a) ->
  project:('a -> 'v option) ->
  ('a, 'tag) case
(** [case tag d ~inject ~project] is the case tagged [tag] whose payload is
    decoded with the directive [d]. [inject] builds the sum value from the
    payload; [project] recovers the payload when the value belongs to this case
    (used for encoding), returning [None] otherwise. *)

val cases : ?name:string -> tag:string -> 'tag t -> ('a, 'tag) case list -> 'a t
(** [cases ?name ~tag tagtype cs] is the codec of a discriminated union. [tag]
    is the name of the sub-directive holding the discriminator, decoded with
    [tagtype] (typically {!string} or an {!enum}). [name], when given, is the
    directive keyword used at the top-level. Tags are compared with structural
    equality.

    The discriminator must appear exactly once among the children, and its value
    must match one of the cases; both are decoding errors otherwise. *)

(** {1 Recursion.} *)

val fix : ('a t -> 'a t) -> 'a t
(** [fix f] ties a recursive codec, e.g. for a tree-shaped configuration:

    {@bcfg[
    group production {
      member www.example.org
      group staging {
        member static.example.org
      }
    }
    ]}

    {[
    type group = { name : string; members : string list; groups : group list }

    let group =
      let open Bcfgt in
      fix @@ fun group ->
      directive ~name:"group" (fun name members groups ->
          { name; members; groups })
      |> req string (fun t -> t.name)
      |> field "member" (list string) (fun t -> t.members)
      |> field "group" (list group) (fun t -> t.groups)
      |> uniq
    ]} *)

(** {1 Decoding and encoding.} *)

val decode : 'a t -> Bcfg.t -> ('a, [> error ]) result
(** [decode t cfg] reads an OCaml value out of the parsed configuration [cfg]
    (as returned by {!Bcfg.parser}). What is expected at the top-level depends
    on the shape of [t]:
    - [some d] (or [list t]) accepts any number of directives named after [d]
      and ignores everything else. A document may therefore be decoded several
      times, once per kind of directive it contains;
    - [uniq d] requires exactly one such directive;
    - [option (uniq d)] requires at most one;
    - a scalar is rejected: a document is a list of directives, not a value.

    Errors carry the path of the faulty directive, e.g.
    ["service > #0 > upstream > port: \"http\" is not a valid integer"]. *)

val encode : 'a t -> 'a -> Bcfg.t
(** [encode t v] turns [v] into a list of directives, ready to be written with
    {!Bcfg.emitter}. Fields are emitted in the order in which they were
    declared, [None] and empty lists emit nothing, and flags are appended to the
    positional parameters.

    @raise Invalid_argument
      if the codec cannot name what it emits (a top-level {!val:directive} or
      {!cases} without a [name]), if a positional parameter is not a scalar, or
      if a value matches none of the declared cases. *)
