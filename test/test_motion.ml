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

(* A card shows its new face from the start: none turns over on the way. *)
let goes_back_face_down () =
  let drawn =
    Table.arrange klondike [ (Waste, [ up "8D"; up "4C"; up "AD" ]) ]
  in
  match Table.play drawn Draw with
  | Error e -> Alcotest.fail (Table.error_to_string e)
  | Ok restacked ->
      let m = Motion.between (lay drawn) (lay restacked) in
      Alcotest.(check bool)
        "all face down at once" true
        (List.for_all
           (fun (c : Motion.card) ->
             match c.placed.face with Down -> true | Up -> false)
           (Motion.at m 0.))

let glides () =
  let a = lay before and b = lay after in
  let m = Motion.between a b in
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

let shows_its_new_face () =
  let m = Motion.between (lay before) (lay after) in
  Alcotest.(check bool)
    "the card uncovered is face up at once" true
    (match (where (Motion.at m 0.) "9C").placed.face with
    | Up -> true
    | Down -> false)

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
    "every card where it is" true
    (List.for_all2
       (fun (m : Motion.card) (c : Layout.card) ->
         Card.equal m.placed.card c.placed.card
         && m.rect.left = c.rect.left && m.rect.top = c.rect.top)
       (Motion.at (Motion.between a a) 0.5)
       a.cards)

let staggered () =
  let deal =
    match Game.Deal.number 1 with
    | Some n -> Table.deal klondike n
    | None -> Alcotest.fail "deal 1 is a deal"
  in
  let laid = lay deal in
  let stock = Layout.dealt_from laid ~width:800. in
  let m = Motion.deal ~from:stock laid in
  let at p =
    List.length
      (List.filter
         (fun (c : Motion.card) ->
           c.rect.left = stock.left && c.rect.top = stock.top)
         (Motion.at m p))
  in
  Alcotest.(check int) "all at the stock at first" 52 (at 0.);
  Alcotest.(check int)
    "with the faces they are dealt" 7
    (List.length
       (List.filter
          (fun (c : Motion.card) ->
            match c.placed.face with Up -> true | Down -> false)
          (Motion.at m 0.)));
  Alcotest.(check bool) "fewer later" true (at 0.5 < at 0.1);
  Alcotest.(check int) "only the stock's own at the end" 24 (at 1.)

let from = { Layout.left = 0.; top = -120.; right = 80.; bottom = 0. }

let row_by_row () =
  let laid =
    lay
      (Table.arrange klondike
         [
           (Tableau 0, [ up "5H" ]);
           (Tableau 1, [ down "9C"; up "4S" ]);
           (Tableau 2, [ down "KD"; down "2C"; up "8H" ]);
         ])
  in
  let m = Motion.deal ~from laid in
  (* In the order they are first seen off the pack. *)
  let set_off =
    List.fold_left
      (fun seen step ->
        List.fold_left
          (fun seen (c : Motion.card) ->
            let name = Card.to_string c.placed.card in
            if c.rect.top > from.top && not (List.mem name seen) then
              name :: seen
            else seen)
          seen
          (Motion.at m (Float.of_int step /. 1000.)))
      [] (List.init 1000 Fun.id)
  in
  Alcotest.(check (list string))
    "a card to each column still short"
    [ "5H"; "9C"; "KD"; "4S"; "2C"; "8H" ]
    (List.rev set_off)

(* Cards leave the top of the pack they are dealt from: the first off is over
   the next until it is well away, and under it where they land. *)
let off_the_top () =
  let pile =
    lay (Table.arrange klondike [ (Tableau 1, [ down "5H"; up "4S" ]) ])
  in
  let m = Motion.deal ~from pile in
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
          Alcotest.test_case "a card shows its new face" `Quick
            shows_its_new_face;
          Alcotest.test_case "the waste goes back face down" `Quick
            goes_back_face_down;
          Alcotest.test_case "moving cards over still ones" `Quick
            moving_over_still;
          Alcotest.test_case "nothing moves" `Quick still;
          Alcotest.test_case "the deal is staggered" `Quick staggered;
          Alcotest.test_case "dealt row by row" `Quick row_by_row;
          Alcotest.test_case "dealt off the top" `Quick off_the_top;
          Alcotest.test_case "a won table bounces away" `Quick bounces_away;
        ] );
    ]
