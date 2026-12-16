(** A solitaire game's rules, as data the {!Table} plays by. *)

(** How a card goes on the one below it. *)
type build =
  | Down_in_alternate_colours  (** A red six on a black seven. *)
  | Up_in_suit  (** The two of hearts on the ace of hearts. *)

(** What an empty pile takes. *)
type base = King | Ace

type column = { face_down : int; face_up : int }
(** What a tableau pile is dealt: [face_down] cards, then [face_up] on them. *)

type tableau = { columns : column list; base : base; build : build }
(** The piles cards are built on, which move a card, or a run of cards that
    keeps [build], at once. *)

type foundations = { count : int; base : base; build : build }
(** The piles a game is won on, which take one card at a time. *)

(** What the stock does when clicked. *)
type stock =
  | Draw of int
      (** Turns that many cards onto the waste, or the waste back over once the
          stock is empty, as often as it is asked. *)

type t = private {
  deck : Card.t list;
  tableau : tableau;
  foundations : foundations;
  stock : stock;
}

val make :
  deck:Card.t list ->
  tableau:tableau ->
  foundations:foundations ->
  stock:stock ->
  t
(** The tableau is dealt round by round, a card to each column still short, and
    the rest of the deck is the stock.

    @raise Invalid_argument
      if the columns take more cards than the deck has, or a count is below
      zero, or the stock draws fewer than one. *)

val piles : t -> Pile.t list
(** Every pile of the game, the stock and waste first. *)
