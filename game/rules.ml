type build = Down_in_alternate_colours | Up_in_suit
type base = King | Ace
type column = { face_down : int; face_up : int }
type tableau = { columns : column list; base : base; build : build }
type foundations = { count : int; base : base; build : build }
type stock = Draw of int

type t = {
  deck : Card.t list;
  tableau : tableau;
  foundations : foundations;
  stock : stock;
}

let make ~deck ~(tableau : tableau) ~(foundations : foundations) ~stock =
  let dealt =
    List.fold_left
      (fun n { face_down; face_up } ->
        if face_down < 0 || face_up < 0 then
          invalid_arg "Rules.make: a column is dealt fewer than no cards";
        n + face_down + face_up)
      0 tableau.columns
  in
  if dealt > List.length deck then
    invalid_arg "Rules.make: the columns take more cards than the deck has";
  if foundations.count < 0 then
    invalid_arg "Rules.make: fewer than no foundations";
  (match stock with
  | Draw n -> if n < 1 then invalid_arg "Rules.make: the stock draws no card");
  { deck; tableau; foundations; stock }

let piles t =
  [ Pile.Stock; Pile.Waste ]
  @ List.init t.foundations.count (fun i -> Pile.Foundation i)
  @ List.mapi (fun i _ -> Pile.Tableau i) t.tableau.columns
