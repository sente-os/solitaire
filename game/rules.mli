(** A solitaire game's rules, as data the {!Table} plays by. *)

(** How a card goes on the one below it. *)
type build =
  | Down_in_alternate_colours  (** A red six on a black seven. *)
  | Down_in_suit  (** The six of hearts on the seven of hearts. *)
  | Down_in_any_suit  (** Any six on any seven. *)
  | Up_in_suit  (** The two of hearts on the ace of hearts. *)

(** What an empty pile takes. *)
type base = King | Ace | Any_card

(** How many cards of a run go from one tableau pile to another at once. *)
type group =
  | Whole_run
  | By_free_space
      (** As many as could go one at a time by way of the empty cells, and of
          the other empty columns where those take any card. *)

type column = { face_down : int; face_up : int }
(** What a tableau pile is dealt: [face_down] cards, then [face_up] on them. *)

(** The piles a game is won on. *)
type foundations =
  | Built of { count : int; base : base; build : build }
      (** They take one card at a time. *)
  | Runs of int
      (** So many, each taking a whole run from King to Ace at once, and giving
          nothing back. *)

type tableau = {
  columns : column list;
  base : base;
  build : build;
  run : build;  (** What the cards moved together keep. *)
  group : group;
  cells : int;  (** Places that hold any one card each. *)
  foundations : foundations;
}
(** Piles cards are built on, which is won when every card is on the
    foundations. *)

(** What a card of a spread is taken off by, with nothing on it. *)
type taken =
  | By_pairs of int
      (** With another, of the spread or the waste, whose rank and its make so
          many, or alone if its own does, to {!Pile.Foundation} 0. *)
  | By_neighbours
      (** Onto the waste, on a card one above or below it, an ace and a king
          being neighbours. The deal turns the stock's first card for it. *)

type spot = { row : int; half : int }
(** Where a card of a spread lies: its row from the top, and how many halves of
    a card from the left. It lies under the cards of the next row half a card to
    either side. *)

type spread = {
  spots : spot list;  (** Row by row, each from the left. *)
  covered : [ `Face_up | `Face_down ];
      (** How a card lies while others lie on it. *)
  taken : taken;
}
(** Cards that lie on one another, as in a pyramid, which is won when they are
    all taken off. *)

type board = Tableau of tableau | Spread of spread

(** What the stock does when clicked. *)
type stock =
  | No_stock  (** Every card is dealt to the board. *)
  | Draw of { cards : int; turns : int option }
      (** Turns that many cards onto the waste, or the waste back over once the
          stock is empty, [turns] times at most, or as often as it is asked. *)
  | Deal_a_row
      (** Deals a card face up onto each tableau pile, one of which may be empty
          only where no pile has a card to spare for it. *)

type t = private { deck : Card.t list; board : board; stock : stock }

val make : deck:Card.t list -> board:board -> stock:stock -> t
(** A tableau is dealt round by round, a card to each column still short, and a
    spread spot by spot; the rest of the deck is the stock.

    @raise Invalid_argument
      if the board takes more cards than the deck has, or fewer with no stock
      for the rest, or a count is below zero, or the stock draws fewer than one,
      or deals a row to a spread. *)

val piles : t -> Pile.t list
(** Every pile of the game, the stock and waste first where it has them, then
    the cells, the foundations and the board. *)

val covering : spread -> spot -> Pile.t list
(** The piles whose cards lie on that spot's. *)
