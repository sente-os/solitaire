module Card = Game.Card
module Deal = Game.Deal
module Pile = Game.Pile
module Table = Game.Table
module Klondike = Game.Klondike

let card name =
  match
    List.find_opt (fun c -> String.equal (Card.to_string c) name) Card.deck
  with
  | Some c -> c
  | None -> Alcotest.failf "no card %s" name

let up name = { Table.card = card name; face = Up }
let down name = { Table.card = card name; face = Down }

let number n =
  match Deal.number n with Some n -> n | None -> Alcotest.failf "no deal %d" n

let names cards = List.map Card.to_string cards

let shown (cards : Table.placed list) =
  List.map
    (fun (p : Table.placed) ->
      match p.face with
      | Up -> Card.to_string p.card
      | Down -> "(" ^ Card.to_string p.card ^ ")")
    cards

let pile =
  Alcotest.testable
    (fun ppf p -> Format.pp_print_string ppf (Pile.to_string p))
    Pile.equal

let error =
  Alcotest.testable
    (fun ppf e -> Format.pp_print_string ppf (Table.error_to_string e))
    (fun a b ->
      String.equal (Table.error_to_string a) (Table.error_to_string b))

let play t move =
  match Table.play t move with
  | Ok t -> t
  | Error e -> Alcotest.failf "refused: %s" (Table.error_to_string e)

let refused expected t move =
  match Table.play t move with
  | Ok _ -> Alcotest.fail "the move was played"
  | Error e -> Alcotest.check error "why" expected e

let klondike = Klondike.rules One
let move from cards onto = Table.Move { from; cards; onto }

(* Deals *)

let first n list = List.filteri (fun i _ -> i < n) list

let microsoft_deals () =
  Alcotest.(check (list string))
    "deal 1"
    [ "JD"; "2D"; "9H"; "JC"; "5D"; "7H"; "7C"; "5H" ]
    (first 8 (names (Deal.shuffle (number 1) Card.deck)));
  Alcotest.(check (list string))
    "deal 617"
    [ "7D"; "AD"; "5C"; "3S"; "5S"; "8C"; "2D"; "AH" ]
    (first 8 (names (Deal.shuffle (number 617) Card.deck)))

let shuffle_keeps_every_card () =
  List.iter
    (fun n ->
      Alcotest.(check (list string))
        (Printf.sprintf "deal %d" n)
        (List.sort String.compare (names Card.deck))
        (List.sort String.compare (names (Deal.shuffle (number n) Card.deck))))
    [ 1; 2; 1_000_000; (1 lsl 31) - 1 ]

let numbers () =
  let valid n = Option.is_some (Deal.number n) in
  Alcotest.(check (list bool))
    "0, 1, 2^31 - 1, 2^31"
    [ false; true; true; false ]
    (List.map valid [ 0; 1; (1 lsl 31) - 1; 1 lsl 31 ])

(* Klondike's deal *)

let klondike_deal () =
  let t = Table.deal klondike (number 1) in
  List.iter
    (fun i ->
      let cards = Table.cards t (Tableau i) in
      Alcotest.(check int) "size" (i + 1) (List.length cards);
      Alcotest.(check (list bool))
        "only the top card is up"
        (List.init (i + 1) (fun j -> j = i))
        (List.map
           (fun (p : Table.placed) ->
             match p.face with Up -> true | Down -> false)
           cards))
    [ 0; 1; 2; 3; 4; 5; 6 ];
  let stock = Table.cards t Stock in
  Alcotest.(check int) "stock" 24 (List.length stock);
  Alcotest.(check bool)
    "stock face down" true
    (List.for_all
       (fun (p : Table.placed) ->
         match p.face with Down -> true | Up -> false)
       stock);
  Alcotest.(check int) "waste" 0 (List.length (Table.cards t Waste));
  Alcotest.(check bool) "not won" false (Table.won t)

let klondike_deals_by_rounds () =
  let dealt = names (Deal.shuffle (number 1) Card.deck) in
  let t = Table.deal klondike (number 1) in
  let at i = List.nth_opt dealt i |> Option.value ~default:"" in
  Alcotest.(check (list string))
    "first column"
    [ at 0 ]
    (List.map
       (fun (p : Table.placed) -> Card.to_string p.card)
       (Table.cards t (Tableau 0)));
  Alcotest.(check (list string))
    "second column: its card of the first round, then of the second"
    [ at 1; at 7 ]
    (List.map
       (fun (p : Table.placed) -> Card.to_string p.card)
       (Table.cards t (Tableau 1)));
  Alcotest.(check (list string))
    "the stock's top card is the first not dealt"
    [ at 28 ]
    (List.filteri
       (fun i _ -> i = 23)
       (List.map
          (fun (p : Table.placed) -> Card.to_string p.card)
          (Table.cards t Stock)))

let same_number_same_deal () =
  let a = Table.deal klondike (number 42)
  and b = Table.deal klondike (number 42) in
  List.iter
    (fun pile ->
      Alcotest.(check (list string))
        (Pile.to_string pile)
        (shown (Table.cards a pile))
        (shown (Table.cards b pile)))
    (Game.Rules.piles klondike)

(* The stock *)

let stock_of names = (Pile.Stock, List.map down names)

let draws_one () =
  let t = Table.arrange klondike [ stock_of [ "2C"; "3C"; "4C" ] ] in
  let t = play t Draw in
  Alcotest.(check (list string))
    "stock" [ "(2C)"; "(3C)" ]
    (shown (Table.cards t Stock));
  Alcotest.(check (list string)) "waste" [ "4C" ] (shown (Table.cards t Waste))

let draws_three () =
  let t =
    Table.arrange (Klondike.rules Three)
      [ stock_of [ "2C"; "3C"; "4C"; "5C"; "6C" ] ]
  in
  let t = play t Draw in
  Alcotest.(check (list string))
    "stock" [ "(2C)"; "(3C)" ]
    (shown (Table.cards t Stock));
  Alcotest.(check (list string))
    "waste, the stock's top card turned first" [ "6C"; "5C"; "4C" ]
    (shown (Table.cards t Waste));
  let t = play t Draw in
  Alcotest.(check (list string))
    "fewer than three left" []
    (shown (Table.cards t Stock));
  Alcotest.(check (list string))
    "waste"
    [ "6C"; "5C"; "4C"; "3C"; "2C" ]
    (shown (Table.cards t Waste))

let turns_the_waste_over () =
  let t = Table.arrange klondike [ stock_of [ "2C"; "3C"; "4C" ] ] in
  let t = play (play (play t Draw) Draw) Draw in
  let t = play t Draw in
  Alcotest.(check (list string))
    "the stock as it was" [ "(2C)"; "(3C)"; "(4C)" ]
    (shown (Table.cards t Stock));
  Alcotest.(check (list string)) "waste" [] (shown (Table.cards t Waste))

let nothing_to_draw () =
  refused Nothing_to_draw (Table.arrange klondike []) Draw

(* The tableau *)

let builds_down_in_alternate_colours () =
  let t =
    Table.arrange klondike
      [
        (Tableau 0, [ up "8S" ]);
        (Tableau 1, [ up "7H" ]);
        (Tableau 2, [ up "7C" ]);
        (Tableau 3, [ up "6D" ]);
      ]
  in
  let t = play t (move (Tableau 1) 1 (Tableau 0)) in
  Alcotest.(check (list string))
    "red seven on black eight" [ "8S"; "7H" ]
    (shown (Table.cards t (Tableau 0)));
  refused Does_not_build t (move (Tableau 2) 1 (Tableau 0));
  refused Does_not_build t (move (Tableau 3) 1 (Tableau 1))

let not_one_lower () =
  let t =
    Table.arrange klondike
      [ (Tableau 0, [ up "8S" ]); (Tableau 1, [ up "6H" ]) ]
  in
  refused Does_not_build t (move (Tableau 1) 1 (Tableau 0))

let king_alone_on_empty () =
  let t =
    Table.arrange klondike
      [
        (Tableau 0, [ up "QH" ]);
        (Tableau 1, [ down "2C"; up "KH" ]);
        (Waste, [ up "QC" ]);
      ]
  in
  refused Does_not_build t (move (Tableau 0) 1 (Tableau 2));
  let t = play t (move (Tableau 1) 1 (Tableau 2)) in
  Alcotest.(check (list string))
    "king moved" [ "KH" ]
    (shown (Table.cards t (Tableau 2)));
  Alcotest.(check (list string))
    "the card below turned up" [ "2C" ]
    (shown (Table.cards t (Tableau 1)));
  let t = play t (move Waste 1 (Tableau 2)) in
  Alcotest.(check (list string))
    "from the waste" [ "KH"; "QC" ]
    (shown (Table.cards t (Tableau 2)))

let moves_a_run () =
  let t =
    Table.arrange klondike
      [
        (Tableau 0, [ down "AC"; up "9D"; up "8S"; up "7H" ]);
        (Tableau 1, [ up "TC" ]);
      ]
  in
  let t = play t (move (Tableau 0) 3 (Tableau 1)) in
  Alcotest.(check (list string))
    "run moved" [ "TC"; "9D"; "8S"; "7H" ]
    (shown (Table.cards t (Tableau 1)));
  Alcotest.(check (list string))
    "turned up" [ "AC" ]
    (shown (Table.cards t (Tableau 0)))

let face_down_stays () =
  let t =
    Table.arrange klondike
      [ (Tableau 0, [ down "9D"; up "8S" ]); (Tableau 1, [ up "TC" ]) ]
  in
  refused Face_down t (move (Tableau 0) 2 (Tableau 1))

let not_a_run () =
  let t =
    Table.arrange klondike
      [ (Tableau 0, [ up "9D"; up "5S" ]); (Tableau 1, [ up "TC" ]) ]
  in
  refused Not_a_run t (move (Tableau 0) 2 (Tableau 1))

(* Foundations *)

let foundations_build_up_in_suit () =
  let t =
    Table.arrange klondike
      [
        (Tableau 0, [ up "2H"; up "AH" ]);
        (Tableau 1, [ up "2S" ]);
        (Tableau 2, [ up "4S" ]);
        (Waste, [ up "3H" ]);
      ]
  in
  refused Does_not_build t (move (Tableau 1) 1 (Foundation 0));
  let t = play t (move (Tableau 0) 1 (Foundation 0)) in
  refused Does_not_build t (move (Tableau 1) 1 (Foundation 0));
  let t = play t (move (Tableau 0) 1 (Foundation 0)) in
  let t = play t (move Waste 1 (Foundation 0)) in
  Alcotest.(check (list string))
    "hearts" [ "AH"; "2H"; "3H" ]
    (shown (Table.cards t (Foundation 0)));
  let t = play t (move (Foundation 0) 1 (Tableau 2)) in
  Alcotest.(check (list string))
    "back to the tableau" [ "4S"; "3H" ]
    (shown (Table.cards t (Tableau 2)))

let one_at_a_time () =
  let t =
    Table.arrange klondike
      [
        (Foundation 0, [ up "AH" ]);
        (Tableau 0, [ up "3H"; up "2S" ]);
        (Waste, [ up "5C"; up "4D" ]);
        (Tableau 1, [ up "6S" ]);
      ]
  in
  refused One_at_a_time t (move (Tableau 0) 2 (Foundation 0));
  refused One_at_a_time t (move Waste 2 (Tableau 1))

let refusals () =
  let t =
    Table.arrange klondike [ stock_of [ "KS" ]; (Tableau 0, [ up "QH" ]) ]
  in
  refused (Cannot_take_from Stock) t (move Stock 1 (Tableau 1));
  refused (Cannot_put_on Waste) t (move (Tableau 0) 1 Waste);
  refused (Cannot_put_on Stock) t (move (Tableau 0) 1 Stock);
  refused Same_pile t (move (Tableau 0) 1 (Tableau 0));
  refused (No_such_pile (Tableau 7)) t (move (Tableau 0) 1 (Tableau 7));
  refused (No_such_pile (Foundation 4)) t (move (Tableau 0) 1 (Foundation 4));
  refused Too_few_cards t (move (Tableau 0) 0 (Tableau 1));
  refused Too_few_cards t (move (Tableau 0) 2 (Tableau 1));
  refused Too_few_cards t (move (Tableau 1) 1 (Tableau 2))

let arrange_refuses_a_pile_not_in_the_rules () =
  Alcotest.check_raises "tableau 7"
    (Invalid_argument "Table.arrange: no tableau 7") (fun () ->
      ignore (Table.arrange klondike [ (Tableau 7, []) ] : Table.t))

(* Double-click and dropping *)

let goes_to_a_foundation_first () =
  let t =
    Table.arrange klondike
      [ (Tableau 0, [ up "AH" ]); (Tableau 1, [ up "2S" ]); (Tableau 2, []) ]
  in
  Alcotest.(check (option pile))
    "an ace" (Some (Foundation 0))
    (Table.destination t ~from:(Tableau 0) ~cards:1)

let goes_to_cards_before_an_empty_column () =
  let t =
    Table.arrange klondike
      [
        (Tableau 0, [ up "KH" ]);
        (Tableau 1, [ up "QS" ]);
        (Tableau 3, [ up "KC" ]);
        (Tableau 4, [ up "9D" ]);
      ]
  in
  Alcotest.(check (option pile))
    "a queen on a king" (Some (Tableau 0))
    (Table.destination t ~from:(Tableau 1) ~cards:1);
  Alcotest.(check (option pile))
    "a king, on the first empty column" (Some (Tableau 2))
    (Table.destination t ~from:(Tableau 3) ~cards:1);
  Alcotest.(check (option pile))
    "nowhere" None
    (Table.destination t ~from:(Tableau 4) ~cards:1)

let drops_what_is_safe () =
  let t =
    Table.arrange klondike
      [
        (Tableau 0, [ up "3C"; up "AH" ]);
        (Tableau 1, [ up "2H" ]);
        (Waste, [ up "2C"; up "AC" ]);
      ]
  in
  let t = Table.drop_safely t in
  Alcotest.(check (list string))
    "aces and twos" []
    (shown (Table.cards t (Tableau 1)));
  Alcotest.(check (list string)) "the waste" [] (shown (Table.cards t Waste));
  Alcotest.(check (list string))
    "a black three waits for the red twos" [ "3C" ]
    (shown (Table.cards t (Tableau 0)))

let drops_once_the_other_colour_is_up () =
  let t =
    Table.arrange klondike
      [
        (Foundation 0, [ up "AC"; up "2C" ]);
        (Foundation 1, [ up "AH"; up "2H" ]);
        (Foundation 2, [ up "AD"; up "2D" ]);
        (Tableau 0, [ up "3C" ]);
      ]
  in
  let t = Table.drop_safely t in
  Alcotest.(check (list string)) "up" [] (shown (Table.cards t (Tableau 0)))

let drops_one_at_a_time () =
  let t =
    Table.arrange klondike
      [ (Tableau 0, [ up "3C"; up "AH" ]); (Waste, [ up "2C"; up "AC" ]) ]
  in
  let tables = Table.safe_drops t in
  Alcotest.(check int) "a table a card" 3 (List.length tables);
  Alcotest.(check (list string))
    "the last is all of them" []
    (shown
       (Table.cards
          (match List.rev tables with last :: _ -> last | [] -> t)
          Waste));
  Alcotest.(check int)
    "none where none is safe" 0
    (List.length
       (Table.safe_drops (Table.arrange klondike [ (Tableau 0, [ up "3C" ]) ])))

(* Winning *)

let wins () =
  let built suit =
    List.filter_map
      (fun (c : Card.t) ->
        if Card.same_suit c { c with suit } then
          Some { Table.card = c; face = Up }
        else None)
      Card.deck
  in
  let spades = built Spades in
  let t =
    Table.arrange klondike
      [
        (Foundation 0, built Clubs);
        (Foundation 1, built Diamonds);
        (Foundation 2, built Hearts);
        ( Foundation 3,
          List.filter
            (fun (p : Table.placed) -> not (Card.equal p.card (card "KS")))
            spades );
        (Tableau 0, [ up "KS" ]);
      ]
  in
  Alcotest.(check bool) "a card left" false (Table.won t);
  let t = play t (move (Tableau 0) 1 (Foundation 3)) in
  Alcotest.(check bool) "won" true (Table.won t)

let rules_check_their_deal () =
  Alcotest.check_raises "too many cards"
    (Invalid_argument
       "Rules.make: the columns take more cards than the deck has") (fun () ->
      ignore
        (Game.Rules.make
           ~deck:[ card "AS" ]
           ~tableau:
             {
               columns = [ { face_down = 1; face_up = 1 } ];
               base = King;
               build = Down_in_alternate_colours;
             }
           ~foundations:{ count = 1; base = Ace; build = Up_in_suit }
           ~stock:(Draw 1)
          : Game.Rules.t))

let () =
  Alcotest.run "game"
    [
      ( "deal",
        [
          Alcotest.test_case "Microsoft's deals" `Quick microsoft_deals;
          Alcotest.test_case "every card, once" `Quick shuffle_keeps_every_card;
          Alcotest.test_case "numbers" `Quick numbers;
        ] );
      ( "klondike",
        [
          Alcotest.test_case "the deal" `Quick klondike_deal;
          Alcotest.test_case "dealt by rounds" `Quick klondike_deals_by_rounds;
          Alcotest.test_case "a number is a deal" `Quick same_number_same_deal;
          Alcotest.test_case "draws one" `Quick draws_one;
          Alcotest.test_case "draws three" `Quick draws_three;
          Alcotest.test_case "turns the waste over" `Quick turns_the_waste_over;
          Alcotest.test_case "nothing to draw" `Quick nothing_to_draw;
          Alcotest.test_case "down in alternate colours" `Quick
            builds_down_in_alternate_colours;
          Alcotest.test_case "one lower" `Quick not_one_lower;
          Alcotest.test_case "a king on an empty column" `Quick
            king_alone_on_empty;
          Alcotest.test_case "a run" `Quick moves_a_run;
          Alcotest.test_case "face down" `Quick face_down_stays;
          Alcotest.test_case "not a run" `Quick not_a_run;
          Alcotest.test_case "foundations up in suit" `Quick
            foundations_build_up_in_suit;
          Alcotest.test_case "one at a time" `Quick one_at_a_time;
          Alcotest.test_case "refusals" `Quick refusals;
          Alcotest.test_case "arranged piles are the rules'" `Quick
            arrange_refuses_a_pile_not_in_the_rules;
          Alcotest.test_case "a foundation first" `Quick
            goes_to_a_foundation_first;
          Alcotest.test_case "cards before an empty column" `Quick
            goes_to_cards_before_an_empty_column;
          Alcotest.test_case "drops what is safe" `Quick drops_what_is_safe;
          Alcotest.test_case "drops one at a time" `Quick drops_one_at_a_time;
          Alcotest.test_case "drops once the other colour is up" `Quick
            drops_once_the_other_colour_is_up;
          Alcotest.test_case "won" `Quick wins;
          Alcotest.test_case "rules check their deal" `Quick
            rules_check_their_deal;
        ] );
    ]
