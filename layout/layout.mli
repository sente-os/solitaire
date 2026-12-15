(** Where a table's piles and cards lie in a window, and what lies under a
    point: the table's geometry, apart from how it is drawn. *)

type point = { x : float; y : float }
type rect = { left : float; top : float; right : float; bottom : float }

type card = {
  pile : Game.Pile.t;
  above : int;  (** How many cards lie on it: 0 for the pile's top card. *)
  placed : Game.Table.placed;
  rect : rect;
}

type t = {
  card_width : float;
  card_height : float;
  piles : (Game.Pile.t * rect) list;  (** Where each pile's first card goes. *)
  cards : card list;  (** In the order they are drawn, the top ones last. *)
}

val make :
  ?lifted:Game.Pile.t * int ->
  ?aspect:float ->
  Game.Table.t ->
  width:float ->
  height:float ->
  gap:float ->
  t
(** The table in the middle of a window of that size, piles [gap] apart: the
    stock, the waste and the foundations in a row above the tableau, the cards
    last drawn fanned on the waste, those left staying where they are as one is
    taken, and a column closed up to fit the window's height. [lifted] leaves
    out that pile's top cards, as they are dragged. A card is [aspect] times as
    high as it is wide, {!aspect} unless given. *)

val card_at : t -> point -> card option
(** The card drawn uppermost at that point. *)

val pile_at : t -> point -> Game.Pile.t option
(** The pile whose place, or a card of it, is at that point. *)

val target : t -> rect -> Game.Pile.t option
(** Where cards dragged to [rect] are dropped: the pile whose top card, or place
    when empty, it overlaps most. *)

val offset : rect -> x:float -> y:float -> rect
val contains : rect -> point -> bool

val aspect : float
(** A card's height to its width, unless told otherwise: two wide to three high.
*)
