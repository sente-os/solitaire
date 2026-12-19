module Card = Game.Card
module Table = Game.Table

type card = { placed : Table.placed; rect : Layout.rect }

(* A card's way: where it starts and ends, and when, as parts of the whole
   motion. *)
type way = {
  placed : Table.placed;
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

let find (cards : Layout.card list) card =
  List.find_opt (fun (c : Layout.card) -> Card.equal c.placed.card card) cards

let slowing p = 1. -. ((1. -. p) ** 3.)

(* As [slowing], but setting off slowly too. *)
let smooth p =
  if p < 0.5 then 4. *. p *. p *. p else 1. -. ((((-2. *. p) +. 2.) ** 3.) /. 2.)

(* Each card from where it starts, those that move [stagger] of the motion after
   one another. *)
let make ~stagger ~ease starts =
  let moves ((c : Layout.card), start) = not (same_rect start c.rect) in
  let moving, still = List.partition moves starts in
  let after_first = Float.of_int (Int.max 1 (List.length moving - 1)) in
  (* The last card starts so that it still has some of the motion. *)
  let stagger = Float.min stagger (0.8 /. after_first) in
  let span = 1. -. (stagger *. after_first) in
  {
    still =
      List.map
        (fun ((c : Layout.card), _) -> { placed = c.placed; rect = c.rect })
        still;
    moving =
      List.mapi
        (fun n ((c : Layout.card), start) ->
          let begins = stagger *. Float.of_int n in
          {
            placed = c.placed;
            start;
            finish = c.rect;
            begins;
            ends = begins +. span;
          })
        moving;
    ease;
  }

let between ?(held = []) (before : Layout.t) (after : Layout.t) =
  let start (c : Layout.card) =
    match (find held c.placed.card, find before.cards c.placed.card) with
    | Some was, _ | None, Some was -> was.rect
    | None, None -> c.rect
  in
  make ~stagger:0. ~ease:slowing (List.map (fun c -> (c, start c)) after.cards)

let deal ~from (layout : Layout.t) =
  let row (card : Layout.card) =
    List.length
      (List.filter
         (fun (c : Layout.card) ->
           Game.Pile.equal c.pile card.pile && c.above > card.above)
         layout.cards)
  in
  (* Stable, so that a row is dealt as its columns lie, left to right. *)
  List.map (fun c -> (row c, c)) layout.cards
  |> List.stable_sort (fun (a, _) (b, _) -> Int.compare a b)
  |> List.map (fun (_, (c : Layout.card)) ->
      match c.pile with
      | Stock -> (c, c.rect)
      | Waste | Cell _ | Foundation _ | Spot _ | Tableau _ -> (c, from))
  |> make ~stagger:0.03 ~ease:smooth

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
  {
    placed = way.placed;
    rect = along way.start way.finish (ease (part way progress));
  }

let at t progress =
  (* A card yet to start lies under those on their way. *)
  let waiting, going =
    List.partition (fun way -> progress <= way.begins) t.moving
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
      (waiting @ landing @ leaving)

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

(* As many cards as a pack's fly: more would take long, and leave more trail
   than is drawn in time. *)
let most_flying = 52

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
    |> List.take most_flying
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
