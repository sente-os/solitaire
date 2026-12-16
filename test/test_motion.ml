module Card = Game.Card
module Pile = Game.Pile
module Table = Game.Table

let klondike = Game.Klondike.rules One

let card text =
  match
    List.find_opt (fun c -> String.equal (Card.to_string c) text) Card.deck
  with
  | Some c -> c
  | None -> invalid_arg text

let up text = { Table.card = card text; face = Up }
let down text = { Table.card = card text; face = Down }
let lay table = Layout.make table ~width:800. ~height:600. ~gap:10.

let where (cards : Motion.card list) text =
  match
    List.find_opt
      (fun (c : Motion.card) ->
        String.equal (Card.to_string c.placed.card) text)
      cards
  with
  | Some c -> c
  | None -> Alcotest.fail (text ^ " is not drawn")

let rect_of (layout : Layout.t) text =
  match
    List.find_opt
      (fun (c : Layout.card) ->
        String.equal (Card.to_string c.placed.card) text)
      layout.cards
  with
  | Some c -> c.rect
  | None -> Alcotest.fail (text ^ " is not laid")

let before =
  Table.arrange klondike
    [ (Tableau 0, [ up "5H" ]); (Tableau 1, [ down "9C"; up "4S" ]) ]

let after =
  match
    Table.play before (Move { from = Tableau 1; cards = 1; onto = Tableau 0 })
  with
  | Ok t -> t
  | Error e -> Alcotest.fail (Table.error_to_string e)

(* The waste turned back into the stock shows its top card until it is over,
   not the one that is to be the stock's top. *)
let turns_back () =
  let drawn =
    Table.arrange klondike [ (Waste, [ up "8D"; up "4C"; up "AD" ]) ]
  in
  match Table.play drawn Draw with
  | Error e -> Alcotest.fail (Table.error_to_string e)
  | Ok restacked ->
      let m = Motion.between (lay drawn) (lay restacked) in
      let top p =
        match List.rev (Motion.at m p) with
        | c :: _ -> Card.to_string c.placed.card
        | [] -> Alcotest.fail "nothing is drawn"
      in
      Alcotest.(check string) "at first" "AD" (top 0.);
      Alcotest.(check string) "as it turns" "AD" (top 0.4)

let glides () =
  let a = lay before and b = lay after in
  let m = Motion.between a b in
  Alcotest.(check bool) "moves" true (Motion.moves m);
  Alcotest.(check (float 0.5))
    "starts where it was" (rect_of a "4S").left
    (where (Motion.at m 0.) "4S").rect.left;
  Alcotest.(check (float 0.5))
    "ends where it is" (rect_of b "4S").top
    (where (Motion.at m 1.) "4S").rect.top;
  let half = (where (Motion.at m 0.5) "4S").rect.left in
  Alcotest.(check bool)
    "past halfway at half the time" true
    (Float.abs (half -. (rect_of b "4S").left)
    < Float.abs (half -. (rect_of a "4S").left))

let turns () =
  let m = Motion.between (lay before) (lay after) in
  let at p = where (Motion.at m p) "9C" in
  Alcotest.(check bool)
    "face down first" true
    (match (at 0.1).placed.face with Down -> true | Up -> false);
  Alcotest.(check (float 0.001)) "edge on halfway" 0. (at 0.5).turned;
  Alcotest.(check bool)
    "face up last" true
    (match (at 1.).placed.face with Up -> true | Down -> false);
  Alcotest.(check (float 0.001)) "flat at the end" 1. (at 1.).turned

let moving_over_still () =
  let m = Motion.between (lay before) (lay after) in
  let order =
    List.map
      (fun (c : Motion.card) -> Card.to_string c.placed.card)
      (Motion.at m 0.5)
  in
  Alcotest.(check string)
    "the moving card last" "4S"
    (match List.rev order with last :: _ -> last | [] -> "")

let still () =
  let a = lay before in
  Alcotest.(check bool)
    "nothing moves" false
    (Motion.moves (Motion.between a a))

let staggered () =
  let deal =
    match Game.Deal.number 1 with
    | Some n -> Table.deal klondike n
    | None -> Alcotest.fail "deal 1 is a deal"
  in
  let laid = lay deal in
  let stock = { Layout.left = 10.; top = 10.; right = 90.; bottom = 130. } in
  let empty = lay (Table.arrange klondike []) in
  let m = Motion.between ~from:stock ~stagger:0.05 empty laid in
  let at p =
    List.length
      (List.filter
         (fun (c : Motion.card) ->
           c.rect.left = stock.left && c.rect.top = stock.top)
         (Motion.at m p))
  in
  Alcotest.(check bool) "all at the stock at first" true (at 0. > 40);
  Alcotest.(check bool)
    "face down there" true
    (List.for_all
       (fun (c : Motion.card) ->
         match c.placed.face with Down -> true | Up -> false)
       (Motion.at m 0.));
  Alcotest.(check bool) "fewer later" true (at 0.5 < at 0.1);
  Alcotest.(check int) "only the stock's own at the end" 24 (at 1.)

let in_order () =
  let both =
    lay
      (Table.arrange klondike
         [ (Tableau 0, [ up "5H" ]); (Tableau 1, [ up "4S" ]) ])
  in
  let empty = lay (Table.arrange klondike []) in
  let from = { Layout.left = 0.; top = 0.; right = 80.; bottom = 120. } in
  let first_off order =
    let m = Motion.between ~from ~stagger:0.5 ?order empty both in
    List.filter_map
      (fun (c : Motion.card) ->
        if c.rect.left > 0. then Some (Card.to_string c.placed.card) else None)
      (Motion.at m 0.25)
  in
  Alcotest.(check (list string)) "as laid" [ "5H" ] (first_off None);
  Alcotest.(check (list string))
    "as ordered" [ "4S" ]
    (first_off
       (Some
          (fun (x : Layout.card) (y : Layout.card) ->
            Pile.compare y.pile x.pile)))

(* Cards leave the top of the pile they are dealt from: the first off is over
   the next until it is well away, and under it where they land. *)
let off_the_top () =
  let pile =
    lay (Table.arrange klondike [ (Tableau 1, [ down "5H"; up "4S" ]) ])
  in
  let empty = lay (Table.arrange klondike []) in
  let from = { Layout.left = 0.; top = 0.; right = 80.; bottom = 120. } in
  let m = Motion.between ~from ~stagger:0.1 empty pile in
  let drawn p =
    List.map
      (fun (c : Motion.card) -> Card.to_string c.placed.card)
      (Motion.at m p)
  in
  Alcotest.(check (list string)) "leaving" [ "4S"; "5H" ] (drawn 0.2);
  Alcotest.(check (list string)) "landing" [ "5H"; "4S" ] (drawn 0.9)

let bounces_away () =
  let won =
    Table.arrange klondike
      (List.mapi
         (fun i (suit : Card.suit) ->
           ( Pile.Foundation i,
             List.filter_map
               (fun (c : Card.t) ->
                 if Card.same_suit c { c with suit } then
                   Some { Table.card = c; face = Up }
                 else None)
               Card.deck ))
         [ Clubs; Diamonds; Hearts; Spades ])
  in
  let layout = lay won in
  let cascade seed = Motion.cascade layout ~width:800. ~height:600. ~seed in
  let stamps = cascade 7 in
  let of_card text =
    List.filter
      (fun (s : Motion.stamp) ->
        match s.placed with
        | Some p -> String.equal (Card.to_string p.card) text
        | None -> false)
      stamps
  in
  let last text =
    match List.rev (of_card text) with
    | s :: _ -> s
    | [] -> Alcotest.fail (text ^ " never flies")
  in
  List.iter
    (fun card ->
      let { Motion.rect; _ } = last (Card.to_string card) in
      Alcotest.(check bool)
        (Card.to_string card ^ " goes out at a side")
        true
        (rect.left < 0. || rect.right > 800.))
    Card.deck;
  Alcotest.(check bool)
    "none below the window" true
    (List.for_all (fun (s : Motion.stamp) -> s.rect.bottom <= 600.) stamps);
  Alcotest.(check bool)
    "they reach its bottom" true
    (List.exists (fun (s : Motion.stamp) -> s.rect.bottom >= 600.) stamps);
  Alcotest.(check bool)
    "a king before its ace" true
    ((last "KS").time < (last "AS").time);
  Alcotest.(check int)
    "four empty places left" 4
    (List.length
       (List.filter (fun (s : Motion.stamp) -> Option.is_none s.placed) stamps));
  let times = List.map (fun (s : Motion.stamp) -> s.time) stamps in
  Alcotest.(check (list (float 0.)))
    "in the order of time"
    (List.sort Float.compare times)
    times;
  Alcotest.(check int)
    "the same for the same seed" (List.length stamps)
    (List.length (cascade 7))

let () =
  Alcotest.run "motion"
    [
      ( "motion",
        [
          Alcotest.test_case "a card glides" `Quick glides;
          Alcotest.test_case "a card turns over" `Quick turns;
          Alcotest.test_case "the waste turns back" `Quick turns_back;
          Alcotest.test_case "moving cards over still ones" `Quick
            moving_over_still;
          Alcotest.test_case "nothing moves" `Quick still;
          Alcotest.test_case "the deal is staggered" `Quick staggered;
          Alcotest.test_case "cards start in their order" `Quick in_order;
          Alcotest.test_case "dealt off the top" `Quick off_the_top;
          Alcotest.test_case "a won table bounces away" `Quick bounces_away;
        ] );
    ]
