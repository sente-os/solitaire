type build =
  | Down_in_alternate_colours
  | Down_in_suit
  | Down_in_any_suit
  | Up_in_suit

type base = King | Ace | Any_card
type group = Whole_run | By_free_space
type column = { face_down : int; face_up : int }

type foundations =
  | Built of { count : int; base : base; build : build }
  | Runs of int

type tableau = {
  columns : column list;
  base : base;
  build : build;
  run : build;
  group : group;
  cells : int;
  foundations : foundations;
}

type taken = By_pairs of int | By_neighbours
type spot = { row : int; half : int }

type spread = {
  spots : spot list;
  covered : [ `Face_up | `Face_down ];
  taken : taken;
}

type board = Tableau of tableau | Spread of spread

type stock =
  | No_stock
  | Draw of { cards : int; turns : int option }
  | Deal_a_row

type t = { deck : Card.t list; board : board; stock : stock }

let count = function Built { count; _ } | Runs count -> count

let make ~deck ~board ~stock =
  let dealt =
    match board with
    | Spread { spots; _ } -> List.length spots
    | Tableau { columns; cells; foundations; _ } ->
        if cells < 0 then invalid_arg "Rules.make: fewer than no cells";
        if count foundations < 0 then
          invalid_arg "Rules.make: fewer than no foundations";
        List.fold_left
          (fun n { face_down; face_up } ->
            if face_down < 0 || face_up < 0 then
              invalid_arg "Rules.make: a column is dealt fewer than no cards";
            n + face_down + face_up)
          0 columns
  in
  if dealt > List.length deck then
    invalid_arg "Rules.make: the board takes more cards than the deck has";
  (match (stock, board) with
  | No_stock, _ ->
      if dealt < List.length deck then
        invalid_arg "Rules.make: no stock for the cards the board leaves"
  | Draw { cards; turns = _ }, _ ->
      if cards < 1 then invalid_arg "Rules.make: the stock draws no card"
  | Deal_a_row, Tableau _ -> ()
  | Deal_a_row, Spread _ ->
      invalid_arg "Rules.make: a row is dealt to a tableau alone");
  { deck; board; stock }

let piles t =
  (match t.stock with
    | No_stock -> []
    | Draw _ -> [ Pile.Stock; Pile.Waste ]
    | Deal_a_row -> [ Pile.Stock ])
  @
  match t.board with
  | Tableau { columns; cells; foundations; _ } ->
      List.init cells (fun i -> Pile.Cell i)
      @ List.init (count foundations) (fun i -> Pile.Foundation i)
      @ List.mapi (fun i _ -> Pile.Tableau i) columns
  | Spread { spots; taken; _ } ->
      (match taken with
        | By_pairs _ -> [ Pile.Foundation 0 ]
        | By_neighbours -> [])
      @ List.mapi (fun i _ -> Pile.Spot i) spots

let covering { spots; _ } { row; half } =
  List.mapi (fun i spot -> (i, spot)) spots
  |> List.filter_map (fun (i, spot) ->
      if spot.row = row + 1 && Int.abs (spot.half - half) = 1 then
        Some (Pile.Spot i)
      else None)
