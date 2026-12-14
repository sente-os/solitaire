(** How cards go from one layout of a table to the next: each card that moved
    glides from where it was to where it is, eased, and a card turned over turns
    on its way; and how a won table is shown off. The window draws {!at} for as
    long as a motion lasts. *)

type card = {
  placed : Game.Table.placed;  (** The face it shows now. *)
  rect : Layout.rect;  (** Where it is, as if it were flat. *)
  turned : float;
      (** How much of its width shows as it turns: 1 flat, 0 edge on. *)
}

type t

val between :
  ?held:Layout.card list ->
  ?from:Layout.rect ->
  ?stagger:float ->
  ?order:(Layout.card -> Layout.card -> int) ->
  ?ease:(float -> float) ->
  Layout.t ->
  Layout.t ->
  t
(** From the first layout to the second. A card in [held], as one dragged and
    let go, starts where it is there. A card that is in the second layout alone
    comes from [from], face down, or appears where it is. Each card that moves
    starts [stagger] of the motion after the one before, 0 unless given, in the
    second layout's order. *)

val moves : t -> bool
(** Whether any card moves or turns. *)

val at : t -> float -> card list
(** The cards as they are drawn when that much of the motion, from 0 to 1, has
    passed: those still first, in the second layout's order, and those moving
    over them. *)

val ease : float -> float
(** How far a card has gone when that much of its time has passed: fast, then
    slowing as it arrives. *)

val smooth : float -> float
(** As {!ease}, but setting off slowly too, as a card dealt does. *)

val fanned : Layout.t -> width:float -> height:float -> gap:float -> Layout.t
(** A won table shown off: each suit in a row of its own, ace to king, fanned
    across a window of that size. *)
