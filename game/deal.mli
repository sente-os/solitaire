(** A numbered deal: the same number always shuffles the same cards. *)

type number = private int
(** From 1 to 2{^ 31} - 1. *)

val number : int -> number option
(** [None] outside 1 to 2{^ 31} - 1. *)

val shuffle : number -> 'a list -> 'a list
(** The cards in the order they are dealt, by Microsoft FreeCell's shuffle: the
    first card is dealt first. Given {!Card.deck}, deal 1 starts [JD 2D 9H JC],
    as it does in every FreeCell. *)
