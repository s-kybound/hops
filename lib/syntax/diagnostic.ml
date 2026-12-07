open Loc
open Utils
(* Small diagnostics library for good error messages *)

(* regarding the displayed line - whether this is the focus or just supporting *)
module Label = struct
  type kind =
    | Primary    (* ie the stuff you go ^^^ hey focus here! *)
    | Secondary  (* ie the stuff you go --- btw take a look here *)

  (* INVARIANT - all labels within a diagnostic
   *             do not have source - they are expected
   *             to be located in the same file *)
  type t = {
    kind : kind;
    span : Span.t;
    msg  : string
  }
end

type kind = Error | Warning | Help | Info

type t = {
  kind     : kind;
  source   : Source.t;
  labels   : Label.t NonEmptyList.t;
  children : t list; (* subdiagnostics *)
  msg      : string
}

let kind_to_string = function
  | Error   -> "ERROR"
  | Warning -> "WARNING"
  | Help    -> "HELP"
  | Info    -> "INFO"

let report t =
  let label_spans = NonEmptyList.map (fun (l : Label.t) -> l.span) t.labels in
  let all_span = NonEmptyList.fold1 Span.cover label_spans in
  let header = Printf.sprintf "[%s]%s:%s: %s" (kind_to_string t.kind)
                                              (Source.to_string t.source)
                                              (Span.to_string all_span)
                                              t.msg
  in
  let body =
      (* for each line of all_span,
       * render line loc, <additional range padding if in multiline loc (start | middle | end)>, <code>
       * then render all labels that belong to that line
       * then combine the lines together *)
      failwith "TODO"
  in
  Printf.sprintf "%s\n%s" header body
