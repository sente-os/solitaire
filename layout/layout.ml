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

let make ?lifted ?(aspect = aspect) table ~width ~height ~gap =
  let rules = Table.rules table in
  let foundations = rules.foundations.count in
  let columns = Int.max (List.length rules.tableau.columns) (foundations + 3) in
  let across =
    (width -. (gap *. Float.of_int (columns + 1))) /. Float.of_int columns
  in
  let down = (height -. (gap *. 3.)) /. (aspect *. 3.5) in
  (* Whole pixels, so that a card's edge is sharp. *)
  let card_width = Float.max 1. (Float.round (Float.min across down)) in
  let card_height = Float.round (card_width *. aspect) in
  let across = (Float.of_int columns *. (card_width +. gap)) -. gap in
  let margin = Float.max gap (Float.round ((width -. across) /. 2.)) in
  let place column row =
    let left = margin +. (Float.of_int column *. (card_width +. gap)) in
    let top = gap +. (Float.of_int row *. (card_height +. gap)) in
    { left; top; right = left +. card_width; bottom = top +. card_height }
  in
  let piles =
    List.map
      (fun pile ->
        let rect =
          match (pile : Pile.t) with
          | Stock -> place 0 0
          | Waste -> place 1 0
          | Foundation i -> place (columns - foundations + i) 0
          | Tableau i -> place i 1
        in
        (pile, rect))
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
          | Some ((Stock | Foundation _ | Tableau _), _) | None ->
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
    | Stock | Foundation _ ->
        List.mapi (fun i placed -> card i placed ~x:0. ~y:0.) cards
  in
  { card_width; card_height; piles; cards = List.concat_map lay piles }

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

let target t rect =
  let top pile slot =
    List.fold_left
      (fun found c -> if Pile.equal c.pile pile then c.rect else found)
      slot t.cards
  in
  let best, _ =
    List.fold_left
      (fun (best, most) (pile, slot) ->
        let area = overlap rect (top pile slot) in
        if area > most then (Some pile, area) else (best, most))
      (None, 0.) t.piles
  in
  best
