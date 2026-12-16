(** A game in play: where every card lies, and the moves its rules allow. A
    table is a value: a move gives a new one, and the old one is what undo
    returns to. *)

type face = Up | Down
type placed = { card : Card.t; face : face }
type t

val deal : Rules.t -> Deal.number -> t
(** The deal of that number, as {!Rules.make} says the tableau is dealt. *)

val arrange : Rules.t -> (Pile.t * placed list) list -> t
(** A table with those piles as given, each from the bottom card up, and the
    rest empty: a position to resume or to try a rule on. The waste's top cards
    are its last draw, as many as the rules draw.

    @raise Invalid_argument if a pile is not one of the rules'. *)

val rules : t -> Rules.t

val cards : t -> Pile.t -> placed list
(** From the bottom card up; empty for a pile the rules do not have. *)

val drawn : t -> int
(** How many of the cards last drawn are still on the waste, its top ones: none
    once they are played, though cards drawn before them are left. *)

type move =
  | Draw  (** The stock's move, as {!Rules.stock} says. *)
  | Move of { from : Pile.t; cards : int; onto : Pile.t }
      (** The top [cards] of [from], taken together onto [onto]. *)

type error =
  | No_such_pile of Pile.t
  | Same_pile
  | Nothing_to_draw  (** Stock and waste are both empty. *)
  | Cannot_take_from of Pile.t  (** The stock's cards are only drawn. *)
  | Cannot_put_on of Pile.t  (** Only the tableau and foundations take cards. *)
  | One_at_a_time
      (** The waste and foundations give, and foundations take, one card. *)
  | Too_few_cards  (** The pile has fewer cards than asked for, or none was. *)
  | Face_down  (** A card asked for is face down. *)
  | Not_a_run  (** The cards asked for do not keep the tableau's build. *)
  | Does_not_build
      (** The card does not go on that pile's top card, or on it empty. *)

val error_to_string : error -> string

val play : t -> move -> (t, error) result
(** The table after the move, with a tableau pile's new top card turned face up.
*)

val won : t -> bool
(** Every card is on the foundations. *)

val destination : t -> from:Pile.t -> cards:int -> Pile.t option
(** Where the top [cards] of [from] go when double-clicked: a foundation that
    takes them, else a tableau pile with cards that does, else an empty one. *)

val safe_drops : t -> t list
(** The tables as each card that no card left could need goes up, one card at a
    time, as {!drop_safely} plays them: none if there is none. *)

val drop_safely : t -> t
(** Every card that no card left on the tableau could need, played to the
    foundations: an ace or a two, or, where the tableau builds in alternate
    colours, a card both of whose lower cards of the other colour are up. *)
