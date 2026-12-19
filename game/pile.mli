(** A place on the table cards lie in. Cells, foundations, spots and tableau
    piles are numbered from 0, left to right, and spots row by row. *)

type t =
  | Stock
  | Waste
  | Cell of int
  | Foundation of int
  | Spot of int  (** One card of a {!Rules.spread}. *)
  | Tableau of int

val equal : t -> t -> bool
val compare : t -> t -> int

val to_string : t -> string
(** [stock], [waste], [cell 0], [foundation 0], [spot 27], [tableau 6]. *)
