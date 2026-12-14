(** Klondike: seven columns, the first of one card and the last of seven, their
    top cards face up; built down in alternate colours, a king alone on an empty
    column; the stock turned over without limit. *)

(** How many cards the stock turns at a time. *)
type draw = One | Three

val rules : draw -> Rules.t
