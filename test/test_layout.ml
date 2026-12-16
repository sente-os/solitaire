module Card = Game.Card
module Pile = Game.Pile
module Table = Game.Table

let card name =
  match
    List.find_opt (fun c -> String.equal (Card.to_string c) name) Card.deck
  with
  | Some c -> c
  | None -> Alcotest.failf "no card %s" name

let up name = { Table.card = card name; face = Up }
let down name = { Table.card = card name; face = Down }
let klondike = Game.Klondike.rules One

let pile =
  Alcotest.testable
    (fun ppf p -> Format.pp_print_string ppf (Pile.to_string p))
    Pile.equal

let place (l : Layout.t) p =
  match List.find_opt (fun (q, _) -> Pile.equal p q) l.piles with
  | Some (_, r) -> r
  | None -> Alcotest.failf "no place for %s" (Pile.to_string p)

let middle (r : Layout.rect) =
  { Layout.x = (r.left +. r.right) /. 2.; y = (r.top +. r.bottom) /. 2. }

let lay ?lifted table =
  Layout.make ?lifted table ~width:800. ~height:600. ~gap:10.

let piles_in_rows () =
  let l = lay (Table.arrange klondike []) in
  let stock = place l Stock and waste = place l Waste in
  let foundation i = place l (Foundation i)
  and tableau i = place l (Tableau i) in
  Alcotest.(check bool)
    "the waste right of the stock" true (waste.left > stock.right);
  Alcotest.(check (float 0.01))
    "the last foundation over the last column" (tableau 6).left
    (foundation 3).left;
  Alcotest.(check bool) "the tableau below" true ((tableau 0).top > stock.bottom);
  Alcotest.(check bool) "within the width" true ((tableau 6).right <= 800.);
  Alcotest.(check (float 0.01))
    "a card's shape" 1.5
    (l.card_height /. l.card_width)

let centred () =
  let l =
    Layout.make (Table.arrange klondike []) ~width:1600. ~height:600. ~gap:10.
  in
  let left = (place l Stock).left
  and right = 1600. -. (place l (Tableau 6)).right in
  Alcotest.(check bool) "room at the sides" true (left > 10.);
  Alcotest.(check (float 1.)) "alike on both" left right

let a_deck's_shape () =
  let l =
    Layout.make ~aspect:1.4
      (Table.arrange klondike [])
      ~width:800. ~height:600. ~gap:10.
  in
  Alcotest.(check (float 1.))
    "as high as told" (l.card_width *. 1.4) l.card_height

let uppermost_card () =
  let t =
    Table.arrange klondike [ (Tableau 0, [ down "2C"; up "9D"; up "8S" ]) ]
  in
  let l = lay t in
  let top = List.find (fun (c : Layout.card) -> c.above = 0) l.cards in
  match Layout.card_at l (middle top.rect) with
  | Some c ->
      Alcotest.(check string) "the top card" "8S" (Card.to_string c.placed.card);
      Alcotest.(check int) "nothing on it" 0 c.above
  | None -> Alcotest.fail "no card"

let a_card_below_by_its_corner () =
  let t = Table.arrange klondike [ (Tableau 0, [ up "9D"; up "8S" ]) ] in
  let l = lay t in
  let nine = List.find (fun (c : Layout.card) -> c.above = 1) l.cards in
  match
    Layout.card_at l { x = nine.rect.left +. 5.; y = nine.rect.top +. 5. }
  with
  | Some c -> Alcotest.(check int) "one card on it" 1 c.above
  | None -> Alcotest.fail "no card"

let empty_places () =
  let l = lay (Table.arrange klondike []) in
  Alcotest.(check (option pile))
    "the stock's place" (Some Stock)
    (Layout.pile_at l (middle (place l Stock)));
  Alcotest.(check (option pile))
    "between piles" None
    (Layout.pile_at l { x = 795.; y = 5. })

let drops_where_it_overlaps_most () =
  let t =
    Table.arrange klondike
      [ (Tableau 0, [ up "9D" ]); (Tableau 1, [ up "TC" ]) ]
  in
  let l = lay t in
  let over = Layout.offset (place l (Tableau 1)) ~x:20. ~y:30. in
  Alcotest.(check (option pile))
    "its own column's neighbour" (Some (Tableau 1)) (Layout.target l over);
  Alcotest.(check (option pile))
    "nowhere" None
    (Layout.target l
       { left = 2000.; top = 2000.; right = 2100.; bottom = 2140. })

let lifted_cards_are_left_out () =
  let t =
    Table.arrange klondike [ (Tableau 0, [ up "9D"; up "8S"; up "7H" ]) ]
  in
  let l = lay ~lifted:(Tableau 0, 2) t in
  Alcotest.(check (list string))
    "left behind" [ "9D" ]
    (List.map (fun (c : Layout.card) -> Card.to_string c.placed.card) l.cards)

let long_columns_fit () =
  let run =
    [ "KS"; "QH"; "JC"; "TD"; "9S"; "8H"; "7C"; "6D"; "5S"; "4H"; "3C"; "2D" ]
  in
  let t =
    Table.arrange klondike
      [
        ( Tableau 0,
          List.map down [ "AS"; "AH"; "AC"; "AD"; "2S"; "2H" ] @ List.map up run
        );
      ]
  in
  let l = Layout.make t ~width:800. ~height:420. ~gap:10. in
  let bottom =
    List.fold_left
      (fun b (c : Layout.card) -> Float.max b c.rect.bottom)
      0. l.cards
  in
  Alcotest.(check bool) "within the height" true (bottom <= 410.001)

let three_fanned () =
  let t =
    Table.arrange
      (Game.Klondike.rules Three)
      [ (Waste, List.map up [ "2C"; "3C"; "4C"; "5C" ]) ]
  in
  let l = lay t in
  let lefts = List.map (fun (c : Layout.card) -> c.rect.left) l.cards in
  match lefts with
  | [ a; b; c; d ] ->
      Alcotest.(check (float 0.01)) "the fourth under the third" a b;
      Alcotest.(check bool) "the top three apart" true (b < c && c < d)
  | _ -> Alcotest.fail "four cards"

(* Taking a card moves none of those left and shows none drawn before. *)
let what_is_left_of_a_draw_stays () =
  let play t move =
    match Table.play t move with
    | Ok t -> t
    | Error e -> Alcotest.fail (Table.error_to_string e)
  in
  let lefts ?lifted t =
    List.filter_map
      (fun (c : Layout.card) ->
        if Pile.equal c.pile Waste then Some c.rect.left else None)
      (lay ?lifted t).cards
  in
  let check = Alcotest.(check (list (float 0.01))) in
  let t =
    Table.arrange
      (Game.Klondike.rules Three)
      [
        (Stock, List.map down [ "KS"; "6C"; "TC"; "KH"; "2C"; "3C" ]);
        (Tableau 0, [ up "7H" ]);
      ]
  in
  let t = play (play t Draw) Draw in
  let place = (place (lay t) Waste).left in
  let second, third =
    match lefts t with
    | [ a; b; c; d; e; f ] ->
        check "the first draw under the second"
          [ place; place; place; place ]
          [ a; b; c; d ];
        (e, f)
    | _ -> Alcotest.fail "six cards"
  in
  Alcotest.(check bool) "fanned" true (place < second && second < third);
  let left = [ place; place; place; place; second ] in
  check "as the king is lifted" left (lefts ~lifted:(Waste, 1) t);
  let t = play t (Move { from = Waste; cards = 1; onto = Tableau 1 }) in
  check "once it is played" left (lefts t);
  let t = play t (Move { from = Waste; cards = 1; onto = Tableau 0 }) in
  check "once the six is too" [ place; place; place; place ] (lefts t);
  check "the first draw, as the ten is lifted" [ place; place; place ]
    (lefts ~lifted:(Waste, 1) t)

let () =
  Alcotest.run "layout"
    [
      ( "klondike",
        [
          Alcotest.test_case "piles in rows" `Quick piles_in_rows;
          Alcotest.test_case "centred in a wide window" `Quick centred;
          Alcotest.test_case "a deck's shape" `Quick a_deck's_shape;
          Alcotest.test_case "the uppermost card" `Quick uppermost_card;
          Alcotest.test_case "a card below, by its corner" `Quick
            a_card_below_by_its_corner;
          Alcotest.test_case "empty places" `Quick empty_places;
          Alcotest.test_case "drops where it overlaps most" `Quick
            drops_where_it_overlaps_most;
          Alcotest.test_case "lifted cards are left out" `Quick
            lifted_cards_are_left_out;
          Alcotest.test_case "long columns fit" `Quick long_columns_fit;
          Alcotest.test_case "three fanned" `Quick three_fanned;
          Alcotest.test_case "what is left of a draw stays" `Quick
            what_is_left_of_a_draw_stays;
        ] );
    ]
