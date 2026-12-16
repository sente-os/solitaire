(** A playing card of the French pack. *)

type suit = Clubs | Diamonds | Hearts | Spades

type rank =
  | Ace
  | Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine
  | Ten
  | Jack
  | Queen
  | King

type colour = Red | Black
type t = { rank : rank; suit : suit }

val colour : t -> colour
val equal : t -> t -> bool
val same_suit : t -> t -> bool

val rank_to_int : rank -> int
(** [Ace] is 1, [King] 13. *)

val follows : rank -> rank -> bool
(** [follows a b] is whether [a] is one above [b]: [follows Two Ace]. *)

val deck : t list
(** The 52 cards, Ace to King, each rank in Clubs, Diamonds, Hearts and Spades:
    the order Microsoft's FreeCell shuffles from, so that a deal's number means
    the same cards. *)

val to_string : t -> string
(** As a deal is written: [AS], [TD], [KH]. *)
