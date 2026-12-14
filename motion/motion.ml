module Card = Game.Card
module Table = Game.Table

type card = { placed : Table.placed; rect : Layout.rect; turned : float }

(* A card's way: where it starts and ends, the face it shows at each, and
   when it starts and ends, as parts of the whole motion. *)
type way = {
  first : Table.placed;
  last : Table.placed;
  start : Layout.rect;
  finish : Layout.rect;
  begins : float;
  ends : float;
}

type t = { still : card list; moving : way list; ease : float -> float }

let same_rect (a : Layout.rect) (b : Layout.rect) =
  Float.equal a.left b.left && Float.equal a.top b.top
  && Float.equal a.right b.right
  && Float.equal a.bottom b.bottom

let same_face (a : Table.placed) (b : Table.placed) =
  match (a.face, b.face) with
  | Up, Up | Down, Down -> true
  | Up, Down | Down, Up -> false

let find (cards : Layout.card list) card =
  List.find_opt (fun (c : Layout.card) -> Card.equal c.placed.card card) cards

let ease p = 1. -. ((1. -. p) ** 3.)

let smooth p =
  if p < 0.5 then 4. *. p *. p *. p else 1. -. ((((-2. *. p) +. 2.) ** 3.) /. 2.)

let between ?(held = []) ?from ?(stagger = 0.) ?order ?(ease = ease)
    (before : Layout.t) (after : Layout.t) =
  let ways =
    List.map
      (fun (c : Layout.card) ->
        let was =
          match find held c.placed.card with
          | Some h -> Some h
          | None -> find before.cards c.placed.card
        in
        match was with
        | Some w -> (c, w.placed, w.rect)
        | None -> (
            (* From the stock it comes face down, and turns on its way. *)
            match from with
            | Some start -> (c, { c.placed with face = Down }, start)
            | None -> (c, c.placed, c.rect)))
      after.cards
  in
  let ways =
    match order with
    | Some order -> List.stable_sort (fun (a, _, _) (b, _, _) -> order a b) ways
    | None -> ways
  in
  let moves (c : Layout.card) first start =
    (not (same_rect start c.rect)) || not (same_face first c.placed)
  in
  let count =
    List.length
      (List.filter (fun (c, first, start) -> moves c first start) ways)
  in
  (* The last card starts so that it still has the rest of the motion. *)
  let stagger =
    if count <= 1 then 0.
    else Float.min stagger (0.8 /. Float.of_int (count - 1))
  in
  let span = 1. -. (stagger *. Float.of_int (Int.max 0 (count - 1))) in
  let _, still, moving =
    List.fold_left
      (fun (n, still, moving) ((c : Layout.card), first, start) ->
        if moves c first start then
          let begins = stagger *. Float.of_int n in
          ( n + 1,
            still,
            {
              first;
              last = c.placed;
              start;
              finish = c.rect;
              begins;
              ends = begins +. span;
            }
            :: moving )
        else
          (n, { placed = c.placed; rect = c.rect; turned = 1. } :: still, moving))
      (0, [], []) ways
  in
  { still = List.rev still; moving = List.rev moving; ease }

let moves t = not (List.is_empty t.moving)
let clamp p = Float.min 1. (Float.max 0. p)

let along (a : Layout.rect) (b : Layout.rect) p : Layout.rect =
  let mix x y = Float.round (x +. ((y -. x) *. p)) in
  {
    left = mix a.left b.left;
    top = mix a.top b.top;
    right = mix a.right b.right;
    bottom = mix a.bottom b.bottom;
  }

let place ~ease way progress =
  let p = clamp ((progress -. way.begins) /. (way.ends -. way.begins)) in
  let rect = along way.start way.finish (ease p) in
  if same_face way.first way.last then { placed = way.last; rect; turned = 1. }
  else if p < 0.5 then { placed = way.first; rect; turned = 1. -. (2. *. p) }
  else { placed = way.last; rect; turned = (2. *. p) -. 1. }

let at t progress =
  (* A card turning where it lies stays among the still ones; a card yet to
     start lies under those on their way. *)
  let turning, gliding =
    List.partition (fun way -> same_rect way.start way.finish) t.moving
  in
  let waiting, going =
    List.partition (fun way -> progress <= way.begins) gliding
  in
  t.still
  @ List.map
      (fun way -> place ~ease:t.ease way progress)
      (turning @ waiting @ going)

let fanned (layout : Layout.t) ~width ~height ~gap : Layout.t =
  let row : Card.suit -> float = function
    | Spades -> 0.
    | Hearts -> 1.
    | Clubs -> 2.
    | Diamonds -> 3.
  in
  let w = layout.card_width and h = layout.card_height in
  let across = Float.max 0. (width -. (2. *. gap) -. w) /. 12. in
  let rows = 4. in
  let down =
    Float.min (h +. gap)
      (Float.max 0. (height -. (2. *. gap) -. h) /. (rows -. 1.))
  in
  let top0 = Float.round ((height -. (h +. (down *. (rows -. 1.)))) /. 2.) in
  let cards =
    List.map
      (fun (c : Layout.card) ->
        let card = c.placed.card in
        let left =
          Float.round
            (gap +. (across *. Float.of_int (Card.rank_to_int card.rank - 1)))
        and top = Float.round (top0 +. (down *. row card.suit)) in
        { c with rect = { left; top; right = left +. w; bottom = top +. h } })
      layout.cards
  in
  (* Row by row, ace first, so a king lies over its queen. *)
  let order (c : Layout.card) =
    (Float.to_int (row c.placed.card.suit) * 13)
    + Card.rank_to_int c.placed.card.rank
  in
  {
    layout with
    cards = List.sort (fun a b -> Int.compare (order a) (order b)) cards;
  }
