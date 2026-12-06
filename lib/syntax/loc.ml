open Utils

(** Position of a single character within a source
 *
 *  [line]   - line number,   0-INDEXED
 *  [col]    - column number, 0-INDEXED
 *  [byte]   - byte number,   0-INDEXED *)
module Pos = struct
  type t = {
    line : int;
    col  : int;
    byte : int
  }

  let pp fmt t =
    Format.fprintf fmt "%d:%d" (t.line + 1) (t.col + 1)

  let to_string = Format.asprintf "%a" pp

  let max a b = if a.byte < b.byte then b else a
  let min a b = if a.byte < b.byte then a else b

  let compare a b = Int.compare a.byte b.byte
end

(** A location representing [start, end_) *)
module Span = struct
  type t = {
    start  : Pos.t;
    end_   : Pos.t
  }

  let make ~start ~end_ =
    (assert (Pos.compare start end_ <= 0));
    { start ; end_ }

  let pp fmt { start; end_ } =
    match Pos.compare start end_ with
    | 0 -> Format.fprintf fmt "%s"    (Pos.to_string start)
    | _ -> Format.fprintf fmt "%s-%s" (Pos.to_string start) (Pos.to_string end_)

  let to_string = Format.asprintf "%a" pp

  (** @return cover of locations [a], [b] *)
  let cover a b = {
      start = Pos.min a.start b.start;
      end_  = Pos.max a.end_  b.end_
  }

  let intersects a b =
    Pos.(compare a.start b.end_ < 0 && compare b.start a.end_ < 0)
end

module Source = struct
  type t = {
    name     : string;
    contents : string
  }

  let equal a b = String.equal a.name b.name

  let pp fmt t = Format.fprintf fmt "%s" t.name

  let to_string = Format.asprintf "%a" pp

  (** @return 0-indexed line of contents without trailing newline *)
  let line_text t n =
    assert (n >= 0);
    (* TODO is the split here good, or should it be inlined in the source *)
    let lines = String.split_on_char '\n' t.contents in
    List.nth_opt lines n
end

type t = {
  source : Source.t;
  span   : Span.t
}

let pp fmt t = Format.fprintf fmt "%s:%s" (Source.to_string t.source) (Span.to_string t.span)

let to_string = Format.asprintf "%a" pp
