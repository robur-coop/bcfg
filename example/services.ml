(* A complete [bcfgt] codec for the configuration file used throughout the
   documentation (see "services.cfg"). It shows every combinator the library
   provides: scalars, [enum], [map], [flag], [req], [field], [opt], [list],
   [cases] (a sum type) and [fix] (a recursive type).

   $ dune exec example/services.exe -- example/services.cfg *)

let ( let* ) = Result.bind
let ( let@ ) finally fn = Fun.protect ~finally fn
let msgf fmt = Format.kasprintf (fun msg -> `Msg msg) fmt

(* The OCaml values we want. *)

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

type group = { name : string; members : string list; groups : group list }

(* The codecs.

   A codec goes both ways: the same value decodes a configuration file into an
   OCaml value and encodes an OCaml value back into a configuration file. *)

(* [enum] maps a fixed set of words to OCaml constructors. Anything else is a
   decoding error. *)
let level = Bcfgt.enum [ ("quiet", Quiet); ("info", Info); ("debug", Debug) ]

(* [map] adapts an existing codec. Here the file speaks in mebibytes and the
   program in bytes. *)
let mebibytes =
  let dec mb = mb * 1024 * 1024 in
  let enc bytes = bytes / (1024 * 1024) in
  Bcfgt.map ~dec ~enc Bcfgt.int

(* A record: one directive, its sub-directives are the fields. [uniq] closes it
   and says "exactly one such directive here". *)
let tls =
  let open Bcfgt in
  directive ~name:"tls" (fun certificate key -> { certificate; key })
  |> field "certificate" string (fun t -> t.certificate)
  |> opt "key" string ~get:(fun t -> t.key)
  |> uniq

(* A sum type: the [kind] sub-directive tells which case we are in. Note that
   the payload codecs do not declare [kind] themselves. *)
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

(* The order of the [req]/[field]/[opt]/[flag] declarations must match the
   order of the arguments of the constructor given to [directive]. *)
let service =
  let open Bcfgt in
  let fn hostname public internal memory weight log listen upstream tls =
    { hostname; public; internal; memory; weight; log; listen; upstream; tls }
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

(* [fix] ties a recursive codec: a group contains groups. *)
let group =
  let open Bcfgt in
  fix @@ fun group ->
  directive ~name:"group" (fun name members groups -> { name; members; groups })
  |> req string (fun t -> t.name)
  |> field "member" (list string) (fun t -> t.members)
  |> field "group" (list group) (fun t -> t.groups)
  |> uniq

let groups = Bcfgt.list group

(* Using them. *)

let pp_level ppf level =
  let str =
    match level with Quiet -> "quiet" | Info -> "info" | Debug -> "debug"
  in
  Format.pp_print_string ppf str

let pp_upstream ppf = function
  | Tcp { host; port } -> Format.fprintf ppf "tcp://%s:%d" host port
  | Unix path -> Format.fprintf ppf "unix://%s" path

let pp_service ppf t =
  Format.fprintf ppf "%s (%s)@\n" t.hostname
    (if t.internal then "internal" else "public");
  Format.fprintf ppf "  memory:   %d byte(s)@\n" t.memory;
  Format.fprintf ppf "  weight:   %.2f@\n" t.weight;
  Format.fprintf ppf "  log:      %a@\n" pp_level t.log;
  Format.fprintf ppf "  listen:   %s@\n"
    (String.concat ", " (List.map string_of_int t.listen));
  Format.fprintf ppf "  upstream: %a@\n" pp_upstream t.upstream;
  match t.tls with
  | Some { certificate; _ } ->
      Format.fprintf ppf "  tls:      %s@\n" certificate
  | None -> ()

let rec pp_group ~indent ppf t =
  let pad = String.make indent ' ' in
  Format.fprintf ppf "%sgroup %s@\n" pad t.name;
  List.iter (fun m -> Format.fprintf ppf "%s  %s@\n" pad m) t.members;
  List.iter (pp_group ~indent:(indent + 2) ppf) t.groups

let run filename =
  let ic = open_in_bin filename in
  let@ () = fun () -> close_in ic in
  let lexbuf = Lexing.from_channel ic in
  (* [Bcfg.parser] gives the untyped tree, [Bcfgt.decode] gives our values. *)
  let* cfg =
    Result.map_error (msgf "%a" Bcfg.pp_error_for_human) (Bcfg.parser lexbuf)
  in
  let* services = Bcfgt.decode service cfg in
  let* groups = Bcfgt.decode groups cfg in
  List.iter (pp_service Format.std_formatter) services;
  List.iter (pp_group ~indent:0 Format.std_formatter) groups;
  (* The other way around: an OCaml value becomes a configuration file. *)
  let extra =
    {
      hostname = "mirror.example.org";
      public = true;
      internal = false;
      memory = 64 * 1024 * 1024;
      weight = 0.25;
      log = Info;
      listen = [ 80 ];
      upstream = Unix "/run/mirror.sock";
      tls = None;
    }
  in
  print_newline ();
  Seq.iter print_string (Bcfg.emitter (Bcfgt.encode service [ extra ]));
  Ok ()

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "services.cfg"
  in
  match run filename with
  | Ok () -> ()
  | Error (`Msg msg) ->
      prerr_endline msg;
      exit 1
