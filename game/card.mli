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

type t = {
  rank : rank;
  suit : suit;
  copy : int;
      (** Which of a game's cards alike it is, from 0: always 0 in one pack. *)
}

val colour : t -> colour

val equal : t -> t -> bool
(** The same card, not another copy of it. *)

val same_suit : t -> t -> bool

val rank_to_int : rank -> int
(** [Ace] is 1, [King] 13. *)

val follows : rank -> rank -> bool
(** [follows a b] is whether [a] is one above [b]: [follows Two Ace]. *)

val of_suits : suit list -> t list
(** The thirteen cards of each suit, Ace to King, each rank in the suits' order;
    a suit given again is another copy of its cards. *)

val deck : t list

(** The 52 cards, Ace to King, each rank in Clubs, Diamonds, Hearts and Spades:
    the order Microsoft's FreeCell shuffles from, so that a deal's number means
    the same cards. *)

val to_string : t -> string
(** As a deal is written: [AS], [TD], [KH]. *)
