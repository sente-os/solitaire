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

(* Cards turned face down together, as the waste back into the stock, lie as
   they lay until they are over, so that the one seen on top stays there. Once
   over, they look alike. *)
let as_they_lay (before : Layout.t) ways =
  let turned_down ((c : Layout.card), first, _) =
    match (first.Table.face, c.placed.face) with
    | Up, Down -> true
    | Up, Up | Down, Up | Down, Down -> false
  in
  let place ((c : Layout.card), _, _) =
    List.find_index
      (fun (b : Layout.card) -> Card.equal b.placed.card c.placed.card)
      before.cards
  in
  let lay =
    List.stable_sort
      (fun a b -> Option.compare Int.compare (place a) (place b))
      (List.filter turned_down ways)
  in
  let _, ways =
    List.fold_left_map
      (fun lay way ->
        match lay with
        | next :: rest when turned_down way -> (rest, next)
        | _ -> (lay, way))
      lay ways
  in
  ways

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
    | None -> as_they_lay before ways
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

(* How much of its time a card has had, from 0 to 1. *)
let part way progress =
  clamp ((progress -. way.begins) /. (way.ends -. way.begins))

let place ~ease way progress =
  let p = part way progress in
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
  (* Cards set off from the top of their pile, the first over the next, and
     land on one another, the last over the one before. *)
  let leaving, landing =
    List.partition (fun way -> part way progress < 0.5) going
  in
  let leaving =
    List.stable_sort (fun a b -> Float.compare b.begins a.begins) leaving
  in
  t.still
  @ List.map
      (fun way -> place ~ease:t.ease way progress)
      (turning @ waiting @ landing @ leaving)

type stamp = {
  time : float;
  placed : Game.Table.placed option;
  rect : Layout.rect;
}

(* How often a card in the air is drawn, and how long after one card the next
   sets off. *)
let frame = 1. /. 60.
let between_cards = 0.25

(* A card's fall, in its heights and widths a second: from the foundations to
   the window's edge in less than a second. *)
let gravity = 11.
let least_speed = 1.8
let most_speed = 5.5

(* The part of its speed a card keeps as it bounces. *)
let bounce = 0.82

let cascade (layout : Layout.t) ~width ~height ~seed =
  let random = Random.State.make [| seed |] in
  let w = layout.card_width and h = layout.card_height in
  (* Every top card first, from the left, then those that were under them. *)
  let order =
    List.stable_sort
      (fun (a : Layout.card) (b : Layout.card) ->
        match Int.compare a.above b.above with
        | 0 -> Float.compare a.rect.left b.rect.left
        | different -> different)
      layout.cards
  in
  let flight starts (card : Layout.card) =
    let speed =
      w *. (least_speed +. Random.State.float random (most_speed -. least_speed))
    in
    let across = if Random.State.bool random then speed else -.speed in
    let rec fly n x y down stamps =
      if x +. w < 0. || x > width then stamps
      else
        let left = Float.round x and top = Float.round y in
        let rect : Layout.rect =
          { left; top; right = left +. w; bottom = top +. h }
        in
        let stamp =
          {
            time = starts +. (Float.of_int n *. frame);
            placed = Some card.placed;
            rect;
          }
        in
        let down = down +. (gravity *. h *. frame) in
        let y = y +. (down *. frame) in
        let y, down =
          if y +. h > height && down > 0. then (height -. h, -.down *. bounce)
          else (y, down)
        in
        fly (n + 1) (x +. (across *. frame)) y down (stamp :: stamps)
    in
    let up = h *. Random.State.float random 2. in
    List.rev (fly 0 card.rect.left card.rect.top (-.up) [])
  in
  (* What a card leaves behind as it sets off: the one it lay on. *)
  let left_behind starts (card : Layout.card) =
    let under =
      List.find_opt
        (fun (c : Layout.card) ->
          Game.Pile.equal c.pile card.pile && c.above = card.above + 1)
        layout.cards
    in
    {
      time = starts;
      placed = Option.map (fun (c : Layout.card) -> c.placed) under;
      rect = card.rect;
    }
  in
  List.mapi
    (fun i card ->
      let starts = Float.of_int i *. between_cards in
      left_behind starts card :: flight starts card)
    order
  |> List.concat
  |> List.stable_sort (fun a b -> Float.compare a.time b.time)
