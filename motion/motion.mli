(** How cards go from one layout of a table to the next: each card that moved
    glides from where it was to where it is, eased, showing the face it has
    there; and how the cards of a won table bounce away. The window draws {!at}
    for as long as a motion lasts. *)

type card = {
  placed : Game.Table.placed;
  rect : Layout.rect;  (** Where it is now. *)
}

type t

val between : ?held:Layout.card list -> Layout.t -> Layout.t -> t
(** From the first layout to the second, every card at once. A card in [held],
    as one dragged and let go, starts where it is there; one in the second
    layout alone appears where it is. *)

val deal : from:Layout.rect -> Layout.t -> t
(** The cards dealt from [from] one after another, as a dealer does: a card to
    each column still short, row by row; what is left is the stock, which lies
    where it is. *)

val at : t -> float -> card list
(** The cards as they are drawn when that much of the motion, from 0 to 1, has
    passed: those still first, in the second layout's order, and those moving
    over them, each set off over those after it and landing under them. *)

type stamp = {
  time : float;
  placed : Game.Table.placed option;
  rect : Layout.rect;
}
(** A card drawn for good at [time], in seconds, over what was drawn before it:
    [None] is the empty place the last card of a pile leaves. *)

val cascade : Layout.t -> width:float -> height:float -> seed:int -> stamp list
(** A won table's cards, 52 at most, setting off one after another, the kings
    first, to fall and bounce along the bottom of a window of that size until
    they are out of it: every place each is drawn at, in the order of time,
    which leaves its trail. The same [seed] is the same cascade. *)
