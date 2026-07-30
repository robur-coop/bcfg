(** [bcfg] is a simple configuration format built on two types: the directive
    and the list of directives. The format is meant to be small enough to be
    read by a human, and regular enough to be processed by a program without any
    ceremony.

    A configuration is a value of type {!type:t}, that is a list of
    {!type:directive}s.

    This module is the {i level 0} interface: it parses a configuration file
    into a tree, and writes such a tree back. Nothing more. If you want to map a
    configuration onto your own OCaml types, have a look at [bcfgt], which is
    built on top of this module.

    {2 The format in one example.}

    The distribution ships an [example/] directory with the configuration file
    used throughout this documentation:

    {@bcfg[
    default www.example.org

    service www.example.org public {
      memory 128
      listen 80
      listen 443
      upstream {
        kind tcp
        host 10.0.0.2
        port 8080
      }
    }
    ]}

    A directive is a name ([service]), a list of parameters ([www.example.org],
    [public]) and a list of children, which are directives again. Everything is
    a string, encoded in UTF-8 (or quoted, when it is not): [bcfg] has no notion
    of number, boolean or date, and never guesses one for you. The first
    directive above parses to:

    {[
    { name= "service"; parameters= ["www.example.org"; "public"]; children=
      [{ name= "memory"; parameters= ["128"]; children= [] };
       { name= "listen"; parameters= ["80"]; children= [] };
       ...] }
    ]}

    {2 Process/examine a configuration file.}

    [bcfg] provides a {!val:parser} function that extracts a value of type
    {!type:t} from a [Lexing.lexbuf] source. Here is how to obtain an OCaml
    value from a configuration file:

    {[
    let of_filepath filename =
      let ic = open_in_bin filename in
      let finally () = close_in ic in
      Fun.protect ~finally @@ fun () ->
      let lexbuf = Lexing.from_channel ~with_positions:true ic in
      match Bcfg.parser lexbuf with
      | Ok t -> t
      | Error err -> Format.kasprintf failwith "%a" Bcfg.pp_error_for_human err
    ]}

    [bcfg] is designed to depend on very little cone (it depends only on Menhir
    and the OCaml runtime). The idea is to be able to use [bcfg] in more
    restricted contexts such as unikernels (where the concept of a file may not
    exist). Reading from a string is just [Lexing.from_string].

    From there, a configuration is an ordinary OCaml value: extracting
    information is pattern matching and list manipulation. For instance,
    collecting the ports on which each service listens:

    {[
    let ( let* ) = Result.bind
    let msgf fmt = Format.kasprintf (fun msg -> `Msg msg) fmt

    type service = { hostname : string; listen : int list }

    let fields name { Bcfg.children; _ } =
      let fn = function
        | { Bcfg.name = name'; parameters = v :: _; _ } when name = name' ->
            Some v
        | _ -> None
      in
      List.filter_map fn children

    let services (t : Bcfg.t) =
      let fn acc directive =
        let* acc = acc in
        match directive with
        | { Bcfg.name = "service"; parameters = hostname :: _; _ } ->
            let ports = fields "listen" directive in
            let none = msgf "%s: invalid port" hostname in
            let* listen =
              List.fold_left
                (fun acc port ->
                  let* acc = acc in
                  let* port = Option.to_result ~none (int_of_string_opt port) in
                  Ok (port :: acc))
                (Ok []) ports
            in
            Ok ({ hostname; listen = List.rev listen } :: acc)
        | _ -> Ok acc
      in
      let* services = List.fold_left fn (Ok []) t in
      Ok (List.rev services)
    ]}

    As you can see, this works, but it is verbose and every codec detail (is the
    field required? is the number valid?) has to be spelled out by hand. This is
    precisely what [bcfgt] does for you, in both directions, from a single
    description of your type. We recommend it as soon as your configuration has
    more than a couple of fields.

    {3 Error handling.}

    A configuration file may be malformed. [bcfg] aims to provide a way of
    explaining and contextualising lexical and syntactic errors from malformed
    configuration files.

    In this case, our type {!type:error} can pinpoint the location of the error
    by associating it with a {!type:Txtloc.t}. There are two main types of
    error:
    + a lexical error, which generally occurs when the document is not in UTF-8
    + a syntactic error

    As regards syntax errors, Menhir suggests contextualising the error in
    accordance with the syntactic rules set out in [bcfg]. In this way, it is
    possible to determine what is missing (such as a closing brace) or what is
    malformed (such as a word appearing in the wrong place) and to obtain a
    clear description of the syntax error. With this in mind, we invite you to
    familiarise yourself with the {!module:Error} module. The [bcfg validate]
    tool is nothing more than this machinery plus {!Txtloc.lines_around_txtloc}
    to show the offending lines.

    {2 Produce a configuration file.}

    [bcfg] provides a way to output content in [bcfg] format from an OCaml value
    of type {!type:t}. The aim is to be able to serialise a configuration file.
    This serialisation may depend on a number of parameters, such as
    indentation, the way in which a string that is not valid UTF-8 is
    represented, or the number of columns allowed before a line break (see
    {!module:Out}).

    {[
    let v ?(children = []) name parameters = { Bcfg.name; parameters; children }

    let encode filename services =
      let fn { hostname; listen } =
        let children =
          List.map (fun p -> v "listen" [ string_of_int p ]) listen
        in
        v ~children "service" [ hostname ]
      in
      let t = List.map fn services in
      let oc = open_out_bin filename in
      let finally () = close_out oc in
      Fun.protect ~finally @@ fun () ->
      Bcfg.emitter t |> Seq.iter (output_string oc)
    ]}

    Whatever [bcfg] is able to parse, it must be able to write back without
    altering it. That property is what the [bcfg iso] tool checks, and what our
    fuzzer tries to break.

    {2 Large files.}

    {!val:parser} builds the whole tree in memory. When the document is too
    large for that, or when only a few directives are of interest, the
    {!module:Stream} module gives a SAX-like view of the same format: a flat
    sequence of lexemes, or one top-level directive at a time. This is what
    [bcfg query] uses when a query does not need to look at the whole document.
*)

type directive = Bcfg_type.directive = {
  name : string;
  parameters : string list;
  children : directive list;
}
(** A directive: a name, its positional parameters and its children. The
    directive [service www.example.org public { listen 80 }] is
    [{ name= "service"; parameters= [ "www.example.org"; "public" ]; children= [
     { name= "listen"; parameters= [ "80" ]; children= [] } ] }].

    The order of the parameters and of the children is the order of the file and
    is preserved when the value is written back. A name may appear several times
    among the children: [bcfg] is not a map, and it is up to the reader to
    decide whether a repetition is a list or an error. *)

type t = Bcfg_type.t
(** A configuration: the list of the top-level directives, in the order in which
    they appear in the document. *)

(** [Txtloc] locates the errors which may occur when manipulating a [bcfg] file.
    A location alone is rarely useful to a human, so the module also re-reads
    the source around it and gives back the lines to display, in the spirit of
    what a compiler prints. This is what [bcfg validate] uses. *)
module Txtloc : sig
  type t
  (** The location of an error: a line, and a range of columns in that line. *)

  val pp : Format.formatter -> t -> unit
  (** Prints a location as [l<line>.<start>-<end>]. *)

  type line =
    | Errored_line of { err : string; around : string * string }
        (** The line on which the error occurs, split into what precedes the
            error, the offending piece of text and what follows it. *)
    | Context_line of string  (** A line printed only to give some context. *)
    | Eof of { errored : bool }
        (** The end of the input, [errored] being [true] when this is where the
            error is (an unterminated block, for instance). *)

  val lines_around_txtloc :
    ?ctx:int -> txtloc:t -> in_channel -> (int * line) list
  (** If the error is located in [txtloc], [lines_around_txtloc ~txtloc ic]
      contextualizes the error based on the file content available via [ic].
      Note that the [ic] used {b must not} be the same as the one used (and
      already consumed) to analyze the [bcfg] file. *)

  val lines_around_txtloc_string :
    ?ctx:int -> txtloc:t -> string -> (int * line) list
  (** Same as {!lines_around_txtloc} but reads the lines from an in-memory
      [string] (the whole file content) instead of an [in_channel]. Useful when
      the input is not seekable (e.g. standard input). *)
end

(** {1 Errors.}

    A configuration file may be malformed, and [bcfg] tries hard to explain why
    rather than to simply refuse it. Errors come in two flavours: the lexer
    rejects a byte or a word ([`Lexer_error]), or the parser reads a token which
    cannot appear where it appears ([`Parser_error]). Both carry a
    {!type:Txtloc.t}, and the syntactic one carries, in addition, the state of
    the automaton, which is the subject of the {!module:Error} module below. *)

(** Introspection of syntax errors.

    The parser of [bcfg] is generated by
    {{:https://cambium.inria.fr/~fpottier/menhir/}Menhir}, with the
    [--table --inspection] flags, and is driven through its {i incremental} API.
    Instead of one function which either returns a value or raises an exception,
    the parser is a state machine: {!val:parser} offers it one token at a time
    and looks at the resulting checkpoint. When the automaton cannot shift the
    token it has just been given, Menhir hands back the environment it was in,
    which is where this module starts.

    From that environment we take the top of the LR stack. It gives two things:
    the {!type:Error.state} the automaton is in, and the grammar symbol which
    brought it there, together with its semantic value. This module re-exports
    these two things with a vocabulary of its own, so that you do not have to
    depend on the generated [Bcfg_parser.MenhirInterpreter] module, nor on the
    names Menhir gives to the productions of our grammar.

    {2 What the value tells you.}

    The symbol is the last one which was {i recognised}, not the token which was
    rejected. In other words, [Error (Terminal Word, "listen")] means "the
    automaton had just read the word [listen], and whatever came next does not
    belong here". The offending piece of text is not in this value: it is
    designated by the {!type:Txtloc.t} which accompanies the error, and
    {!val:Txtloc.lines_around_txtloc} turns it into printable lines.

    Because the type is a GADT, the semantic value is typed: matching
    [Terminal Word] gives a [string], matching [Non_terminal Directive] gives a
    {!type:directive}. This is what allows an error message to quote the name of
    the directive which was left open, rather than a byte offset.

    {2 How to use it.}

    Handling an error is a pattern matching on the pair made of the state number
    and the symbol. Here is a fragment of what [bcfg validate] does:

    {[
    let pp_error_message ppf (state, Bcfg.Error.Error (symbol, v)) =
      match (state, symbol) with
      | 10, Bcfg.Error.Terminal LBrace ->
          Format.fprintf ppf
            "An opening curly bracket must always be followed by a line break."
      | 11, Bcfg.Error.Non_terminal Newlines ->
          Format.fprintf ppf "Missing a subdirective."
      | 15, Bcfg.Error.Non_terminal Directive ->
          Format.fprintf ppf
            "The subdirective %S should be followed by a closing curly bracket."
            v.Bcfg.name
      | state, _ -> Format.fprintf ppf "Invalid syntax (state %d)." state

    let pp_error ~content ppf = function
      | `Parser_error (txtloc, Some err) ->
          Format.fprintf ppf "Error at %a:@\n%a@\n" Bcfg.Txtloc.pp txtloc
            pp_error_message err;
          let lines = Bcfg.Txtloc.lines_around_txtloc_string ~txtloc content in
          List.iter (pp_line ppf) lines
      | _ -> Format.fprintf ppf "Invalid syntax@\n"
    ]}

    {2 How to find the state numbers.}

    The numbers are the ones Menhir itself uses. Running

    {@shell[
    $ menhir --list-errors lib/bcfg_parser.mly
    ]}

    (the build already does it, the result is [parser.messages]) enumerates
    every way of reaching an error state, and each entry looks like this:

    {@text[
    config: WORD RBRACE
    ##
    ## Ends in an error in state: 4.
    ##
    ## directive -> WORD . list(WORD) children [ WORD RBRACE EOF ]
    ##
    ## The known suffix of the stack is as follows:
    ## WORD
    ]}

    which reads: an input of the shape [WORD RBRACE] fails in state [4], the dot
    shows how far the automaton got in the production, and the known suffix of
    the stack ([WORD]) tells you which constructor of {!type:Error.symbol} will
    be on top, here [Terminal Word]. The pair to match is therefore
    [(4, Terminal Word)], and the value bound is the word itself, which the
    message can quote.

    {b The numbers are not stable}: they change as soon as the grammar changes.
    A pattern matching on them must always end with a default case, and it is
    worth testing the messages you write (this is what [test/invalid.t] does).
    Reading the chapter of the Menhir manual about the incremental and
    inspection APIs is recommended before going further. *)
module Error : sig
  type state = int
  (** The number of a state of the LR automaton, as reported by
      [menhir --list-errors]. *)

  (** The terminal symbols of the grammar, that is the tokens produced by the
      lexer, indexed by the type of their semantic value. *)
  type 'a terminal =
    | Error : unit terminal
        (** Menhir's [error] pseudo-token. Our grammar has no error production,
            so it never appears in practice. *)
    | Word : string terminal  (** A word, quoted or not, already unescaped. *)
    | RBrace : unit terminal  (** [}] *)
    | LBrace : unit terminal  (** [{] *)
    | Newline : unit terminal
        (** A line break, possibly preceded by a comment. *)
    | Eof : unit terminal  (** The end of the input. *)

  (** The non-terminal symbols of the grammar, that is the constructs which have
      been recognised so far, indexed by the type of their semantic value. *)
  type 'a non_terminal =
    | Directives : directive list non_terminal
        (** A list of directives at the same level. *)
    | Newlines : unit non_terminal  (** A run of line breaks. *)
    | Parameters : string list non_terminal
        (** The parameters which follow the name of a directive. *)
    | Directive : directive non_terminal  (** A complete directive. *)
    | Children : directive list non_terminal
        (** The block between [{] and [}]. *)
    | Top : t non_terminal  (** The whole configuration. *)

  (** A grammar symbol, terminal or not. *)
  type 'a symbol =
    | Terminal : 'a terminal -> 'a symbol
    | Non_terminal : 'a non_terminal -> 'a symbol

  type t =
    | Error : 'a symbol * 'a -> t
        (** The symbol on top of the stack when the error was detected, together
            with its semantic value. The existential quantification is what lets
            the two travel together; matching the symbol reveals the type of the
            value. *)
end

type error =
  [ `Lexer_error of
    Txtloc.t * [ `Invalid_character of char | `Message of string ]
  | `Parser_error of Txtloc.t * (Error.state * Error.t) option
  | `Rejected ]
(** Type of errors:
    - [`Lexer_error] is a byte which cannot start a word ([`Invalid_character])
      or a word which is malformed, such as an unterminated quote or a sequence
      which is not valid UTF-8 ([`Message]);
    - [`Parser_error] is a token which cannot appear where it appears. The
      second component is [None] only when the very first token is already
      wrong, in which case the stack is empty and there is nothing to inspect;
      see {!module:Error} for what to do with it otherwise;
    - [`Rejected] is Menhir's rejection of the input. Since we stop at the first
      error and our grammar has no error production, it does not happen in
      practice. *)

val pp_error_for_human : Format.formatter -> error -> unit
(** Simple pretty-printer for {!type:error} values. It says what kind of error
    occurred, and nothing more: it does not print the location, nor the context.
    Producing a good message is the job of the caller, with {!module:Error} and
    {!module:Txtloc}, as [bcfg validate] does. *)

val parser : Lexing.lexbuf -> (t, [> error ]) result
(** [parser lexbuf] parses a whole configuration from [lexbuf] and returns the
    list of its top-level directives. The whole document is held in memory; see
    {!module:Stream} when this is not acceptable.

    Comments and blank lines are not part of the tree: they are consumed by the
    lexer and do not survive a round-trip through {!val:emitter}. *)

module Out : sig
  type cfg
  (** Type for output configuration values. *)

  val config :
    ?margin:int ->
    ?indent:int ->
    ?tab:bool ->
    ?escape:[ `All_with_hex | `Normal ] ->
    ?hex:[ `Lower | `Upper ] ->
    unit ->
    cfg
  (** [config ()] allows you to define a configuration for how to generate a
      {b bcfg} configuration file:
      - [margin] (unlimited by default) is the number of columns after which a
        long parameter is wrapped, using the {i RFC 822} continuation of the
        format (a backslash at the end of the line, inside double quotes);
      - [indent] (2 by default) is the number of spaces per nesting level, or
        the width of a tab stop when [tab] is set;
      - [tab] ([false] by default) indents with tab characters instead of
        spaces;
      - [escape] ([`Normal] by default) writes every byte which is not valid
        UTF-8 as [\\xNN] when it is [`All_with_hex], and otherwise only escapes
        what has to be;
      - [hex] ([`Lower] by default) selects the alphabet of these hexadecimal
        escapes.

      These are the settings behind the corresponding options of [bcfg lint]. *)
end

val emitter : ?cfg:Out.cfg -> t -> string Seq.t
(** [emitter ?cfg t] renders [t] as a sequence of chunks, ready to be written to
    a channel or concatenated. Feeding the result back to {!val:parser} gives
    [t] again, whatever [cfg] is: the output configuration only affects the
    layout, never the content. *)

val pp_as_ocaml_value : Format.formatter -> t -> unit
(** [pp_as_ocaml_value ppf t] prints [t] as an OCaml value (the very shape of
    {!type:directive}), which is handy when debugging or when writing a test
    expectation. *)

module Stream = Bcfg_stream
(** Fully streaming, SAX-like API. See {!Bcfg_stream}. *)

(**/**)

val unescape : string -> string
