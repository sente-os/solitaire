module Pile = Game.Pile
module Table = Game.Table
module Rules = Game.Rules

type point = { x : float; y : float }
type rect = { left : float; top : float; right : float; bottom : float }
type card = { pile : Pile.t; above : int; placed : Table.placed; rect : rect }

type t = {
  card_width : float;
  card_height : float;
  piles : (Pile.t * rect) list;
  cards : card list;
}

(* Fomin's cards, and most, are two wide to three high. *)
let aspect = 1.5

(* How far a column's cards show below the next, as parts of a card's height:
   a face-up card shows its corner's rank and suit. *)
let face_down_step = 0.1
let face_up_step = 0.26

(* How far the cards last drawn show beside each other, as a part of a card's
   width. *)
let fan_step = 0.22

let offset r ~x ~y =
  {
    left = r.left +. x;
    top = r.top +. y;
    right = r.right +. x;
    bottom = r.bottom +. y;
  }

let contains r (p : point) =
  p.x >= r.left && p.x < r.right && p.y >= r.top && p.y < r.bottom

(* How far down a row of a spread lies from the one above it, as a part of a
   card's height: its corners show, and some of its middle. *)
let row_step = 0.42

(* The cards a row dealt from the stock leaves of it show beside the next. *)
let dealing_step = 0.12

(* Where the piles lie: how many cards across and down, the gaps between aside,
   and where each is, in cards and gaps from the top left. *)
type plan = { across : int; down : float; gaps : int; at : Pile.t -> place }

and place = { column : float; row : float; under : int }
(** [under] so many gaps. *)

let tableau_plan (rules : Rules.t) (tableau : Rules.tableau) =
  let foundations =
    match tableau.foundations with Built { count; _ } | Runs count -> count
  in
  (* The stock and waste, and a place left empty for their fans. *)
  let stock =
    match rules.stock with No_stock -> 0 | Draw _ -> 3 | Deal_a_row -> 2
  in
  let across =
    Int.max (List.length tableau.columns) (stock + tableau.cells + foundations)
  in
  let place column row = { column = Float.of_int column; row; under = 1 } in
  {
    across;
    down = 3.5;
    gaps = 3;
    at =
      (function
      | Stock -> place 0 0.
      | Waste -> place 1 0.
      | Cell i -> place (stock + i) 0.
      | Foundation i -> place (across - foundations + i) 0.
      | Spot i | Tableau i -> { (place i 1.) with under = 2 });
  }

let spread_plan (spread : Rules.spread) =
  let widest, last =
    List.fold_left
      (fun (widest, last) (spot : Rules.spot) ->
        (Int.max widest spot.half, Int.max last spot.row))
      (0, 0) spread.spots
  in
  let across = (widest / 2) + 1 in
  let down = 1. +. (Float.of_int last *. row_step) in
  let spot i =
    match List.nth_opt spread.spots i with
    | Some { row; half } ->
        {
          column = Float.of_int half /. 2.;
          row = Float.of_int row *. row_step;
          under = 1;
        }
    | None -> { column = 0.; row = 0.; under = 1 }
  in
  let is_one_peak =
    match spread.spots with _ :: { row = 0; _ } :: _ -> false | _ -> true
  in
  (* One peak leaves room at both its sides; more have the stock and waste in
     the middle under them. *)
  let first, row, under =
    if is_one_peak then (0, 0., 1) else ((across / 2) - 1, down, 2)
  in
  let place column = { column = Float.of_int column; row; under } in
  {
    across;
    down = (if is_one_peak then down else down +. 1.);
    gaps = (if is_one_peak then 2 else 3);
    at =
      (function
      | Stock -> place first
      | Waste -> place (first + 1)
      | Cell _ | Foundation _ | Tableau _ -> place (across - 1)
      | Spot i -> spot i);
  }

let make ?lifted ?(aspect = aspect) table ~width ~height ~gap =
  let rules = Table.rules table in
  let plan =
    match rules.board with
    | Tableau tableau -> tableau_plan rules tableau
    | Spread spread -> spread_plan spread
  in
  let across =
    (width -. (gap *. Float.of_int (plan.across + 1)))
    /. Float.of_int plan.across
  in
  let down =
    (height -. (gap *. Float.of_int plan.gaps)) /. (aspect *. plan.down)
  in
  (* Whole pixels, so that a card's edge is sharp. *)
  let card_width = Float.max 1. (Float.round (Float.min across down)) in
  let card_height = Float.round (card_width *. aspect) in
  let across = (Float.of_int plan.across *. (card_width +. gap)) -. gap in
  let margin = Float.max gap (Float.round ((width -. across) /. 2.)) in
  let slot pile =
    let { column; row; under } = plan.at pile in
    let left = Float.round (margin +. (column *. (card_width +. gap)))
    and top =
      Float.round ((gap *. Float.of_int under) +. (row *. card_height))
    in
    { left; top; right = left +. card_width; bottom = top +. card_height }
  in
  let is_gone pile =
    match (pile : Pile.t) with
    | Spot _ -> List.is_empty (Table.cards table pile)
    | Stock | Waste | Cell _ | Foundation _ | Tableau _ -> false
  in
  let piles =
    List.filter_map
      (fun pile -> if is_gone pile then None else Some (pile, slot pile))
      (Rules.piles rules)
  in
  let shown pile =
    let cards = Table.cards table pile in
    match lifted with
    | Some (from, n) when Pile.equal from pile ->
        List.filteri (fun i _ -> i < List.length cards - n) cards
    | Some _ | None -> cards
  in
  let lay (pile, slot) =
    let cards = shown pile in
    let count = List.length cards in
    let card i placed ~x ~y =
      (* Whole pixels, as the card's width and height are. *)
      {
        pile;
        above = count - 1 - i;
        placed;
        rect = offset slot ~x:(Float.round x) ~y:(Float.round y);
      }
    in
    match pile with
    | Tableau _ ->
        let step (placed : Table.placed) =
          match placed.face with Down -> face_down_step | Up -> face_up_step
        in
        let steps =
          List.filteri (fun i _ -> i < count - 1) cards |> List.map step
        in
        let wanted = card_height *. List.fold_left ( +. ) 0. steps in
        let room = height -. gap -. slot.bottom in
        let closing =
          if wanted > room && wanted > 0. then room /. wanted else 1.
        in
        let _, laid =
          List.fold_left_map
            (fun y (i, placed) ->
              ( y +. (step placed *. card_height *. closing),
                card i placed ~x:0. ~y ))
            0.
            (List.mapi (fun i placed -> (i, placed)) cards)
        in
        laid
    | Waste ->
        let fanned =
          match lifted with
          | Some (Pile.Waste, n) -> Table.drawn table - n
          | Some ((Stock | Cell _ | Foundation _ | Spot _ | Tableau _), _)
          | None ->
              Table.drawn table
        in
        List.mapi
          (fun i placed ->
            let from_top = count - 1 - i in
            let x =
              Float.of_int (Int.max 0 (fanned - 1 - from_top))
              *. fan_step *. card_width
            in
            card i placed ~x ~y:0.)
          cards
    | Stock ->
        let row =
          match (rules.stock, rules.board) with
          | Deal_a_row, Tableau { columns; _ } -> List.length columns
          | (No_stock | Draw _ | Deal_a_row), _ -> Int.max 1 count
        in
        List.mapi
          (fun i placed ->
            let x = Float.of_int (i / row) *. dealing_step *. card_width in
            card i placed ~x ~y:0.)
          cards
    | Cell _ | Foundation _ | Spot _ ->
        List.mapi (fun i placed -> card i placed ~x:0. ~y:0.) cards
  in
  { card_width; card_height; piles; cards = List.concat_map lay piles }

let dealt_from t ~width =
  match List.find_opt (fun (pile, _) -> Pile.equal pile Pile.Stock) t.piles with
  | Some (_, stock) -> stock
  | None ->
      let left = Float.round ((width -. t.card_width) /. 2.) in
      { left; top = -.t.card_height; right = left +. t.card_width; bottom = 0. }

let card_at t p =
  List.fold_left
    (fun found c -> if contains c.rect p then Some c else found)
    None t.cards

let pile_at t p =
  match card_at t p with
  | Some c -> Some c.pile
  | None ->
      List.find_map
        (fun (pile, rect) -> if contains rect p then Some pile else None)
        t.piles

let overlap a b =
  let w = Float.min a.right b.right -. Float.max a.left b.left
  and h = Float.min a.bottom b.bottom -. Float.max a.top b.top in
  if w > 0. && h > 0. then w *. h else 0.

let target t ~takes rect =
  let top pile slot =
    List.fold_left
      (fun found c -> if Pile.equal c.pile pile then c.rect else found)
      slot t.cards
  in
  let best, _ =
    List.fold_left
      (fun (best, most) (pile, slot) ->
        let area = overlap rect (top pile slot) in
        if area > most && takes pile then (Some pile, area) else (best, most))
      (None, 0.) t.piles
  in
  best
