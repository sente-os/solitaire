(** A place on the table cards lie in. Foundations and tableau piles are
    numbered from 0, left to right. *)

type t = Stock | Waste | Foundation of int | Tableau of int

val equal : t -> t -> bool
val compare : t -> t -> int

val to_string : t -> string
(** [stock], [waste], [foundation 0], [tableau 6]. *)
