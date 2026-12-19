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

let cells_and_foundations_over_the_columns () =
  let l = lay (Table.arrange Game.Freecell.rules []) in
  let left p = (place l p).left in
  Alcotest.(check (list (float 0.01)))
    "four cells, then four foundations"
    (List.init 8 (fun i -> left (Tableau i)))
    (List.init 4 (fun i -> left (Cell i))
    @ List.init 4 (fun i -> left (Foundation i)));
  Alcotest.(check bool)
    "within the width" true
    ((place l (Tableau 7)).right <= 800.)

(* In a window as tall, and half as wide again. *)
let ten_columns_are_as_large_as_seven () =
  let card rules ~width =
    (Layout.make (Table.arrange rules []) ~width ~height:552. ~gap:10.)
      .card_width
  in
  let seven = card klondike ~width:768. in
  List.iter
    (fun rules ->
      Alcotest.(check bool)
        "as large" true
        (card rules ~width:1092. >= seven -. 1.))
    [ Game.Spider.rules One; Game.Tripeaks.rules; klondike ]

let deal_one =
  match Game.Deal.number 1 with
  | Some n -> n
  | None -> invalid_arg "deal 1 is a deal"

let inside (l : Layout.t) ~width ~height =
  List.for_all
    (fun (r : Layout.rect) ->
      r.left >= 0. && r.top >= 0. && r.right <= width && r.bottom <= height)
    (List.map snd l.piles @ List.map (fun (c : Layout.card) -> c.rect) l.cards)

let every_deal_fits () =
  List.iter
    (fun (name, rules) ->
      List.iter
        (fun (width, height) ->
          let l =
            Layout.make (Table.deal rules deal_one) ~width ~height ~gap:10.
          in
          Alcotest.(check bool)
            (Printf.sprintf "%s in %g by %g" name width height)
            true (inside l ~width ~height))
        [ (768., 552.); (480., 360.); (1600., 500.) ])
    [
      ("Klondike", klondike);
      ("Spider", Game.Spider.rules One);
      ("FreeCell", Game.Freecell.rules);
      ("Pyramid", Game.Pyramid.rules);
      ("TriPeaks", Game.Tripeaks.rules);
    ]

(* The stock, the waste and the pairs taken off lie clear of the spread. *)
let spreads_are_clear () =
  List.iter
    (fun rules ->
      let l = lay (Table.deal rules deal_one) in
      let spots, others =
        List.partition
          (fun (pile, _) ->
            match (pile : Pile.t) with
            | Spot _ -> true
            | Stock | Waste | Cell _ | Foundation _ | Tableau _ -> false)
          l.piles
      in
      let apart (a : Layout.rect) (b : Layout.rect) =
        a.right <= b.left || b.right <= a.left || a.bottom <= b.top
        || b.bottom <= a.top
      in
      Alcotest.(check bool)
        "apart" true
        (List.for_all
           (fun (_, a) -> List.for_all (fun (_, b) -> apart a b) spots)
           others))
    [ Game.Pyramid.rules; Game.Tripeaks.rules ]

let a_taken_card_leaves_no_place () =
  let l = lay (Table.arrange Game.Pyramid.rules [ (Spot 3, [ up "9D" ]) ]) in
  Alcotest.(check (list string))
    "one spot"
    [ "stock"; "waste"; "foundation 0"; "spot 3" ]
    (List.map (fun (pile, _) -> Pile.to_string pile) l.piles)

let dealt_from_the_stock_or_above () =
  let from rules =
    let l = lay (Table.arrange rules []) in
    (l, Layout.dealt_from l ~width:800.)
  in
  let l, stock = from klondike in
  Alcotest.(check (float 0.01)) "the stock" (place l Stock).left stock.left;
  let _, above = from Game.Freecell.rules in
  Alcotest.(check (float 0.01)) "out of sight" 0. above.bottom;
  Alcotest.(check (float 1.)) "in the middle" 400. (middle above).x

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
    "its own column's neighbour" (Some (Tableau 1))
    (Layout.target l ~takes:(Fun.const true) over);
  Alcotest.(check (option pile))
    "nowhere" None
    (Layout.target l ~takes:(Fun.const true)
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
          Alcotest.test_case "cells and foundations over the columns" `Quick
            cells_and_foundations_over_the_columns;
          Alcotest.test_case "every deal fits" `Quick every_deal_fits;
          Alcotest.test_case "ten columns are as large as seven" `Quick
            ten_columns_are_as_large_as_seven;
          Alcotest.test_case "spreads are clear" `Quick spreads_are_clear;
          Alcotest.test_case "a taken card leaves no place" `Quick
            a_taken_card_leaves_no_place;
          Alcotest.test_case "dealt from the stock or above" `Quick
            dealt_from_the_stock_or_above;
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
