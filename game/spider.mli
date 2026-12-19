(** Spider: two packs, ten columns, built down whatever the suit; only a run in
    suit moves together, and one from King to Ace leaves the table. The stock
    deals a card to every column, five times. *)

(** How many suits its 104 cards are of: the fewer, the easier. *)
type suits = One | Two | Four

val rules : suits -> Rules.t
