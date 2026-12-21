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

(* FreeCell *)

let freecell = Game.Freecell.rules

let freecell_deal () =
  let t = Table.deal freecell (number 1) in
  Alcotest.(check (list string))
    "deal 1's first column, as every FreeCell has it"
    [ "JD"; "KD"; "2S"; "4C"; "3S"; "6D"; "6S" ]
    (shown (Table.cards t (Tableau 0)));
  Alcotest.(check (list int))
    "the whole pack" [ 7; 7; 7; 7; 6; 6; 6; 6 ]
    (List.init 8 (fun i -> List.length (Table.cards t (Tableau i))));
  Alcotest.(check (list string))
    "no stock" []
    (List.filter_map
       (function
         | (Pile.Stock | Waste) as p -> Some (Pile.to_string p)
         | Cell _ | Foundation _ | Spot _ | Tableau _ -> None)
       (Game.Rules.piles freecell));
  refused (No_such_pile Stock) t Draw

let a_cell_holds_one_card () =
  let t =
    Table.arrange freecell
      [ (Tableau 0, [ up "5H"; up "9D"; up "8S" ]); (Tableau 1, [ up "6S" ]) ]
  in
  refused One_at_a_time t (move (Tableau 0) 2 (Cell 0));
  let t = play t (move (Tableau 0) 1 (Cell 0)) in
  Alcotest.(check (list string))
    "in the cell" [ "8S" ]
    (shown (Table.cards t (Cell 0)));
  refused Does_not_build t (move (Tableau 0) 1 (Cell 0));
  let t = play t (move (Tableau 0) 1 (Cell 1)) in
  let t = play t (move (Tableau 0) 1 (Tableau 1)) in
  let t = play t (move (Cell 1) 1 (Tableau 0)) in
  let t = play t (move (Cell 0) 1 (Tableau 0)) in
  Alcotest.(check (list string))
    "any card on an empty column, and out of a cell" [ "9D"; "8S" ]
    (shown (Table.cards t (Tableau 0)))

(* Columns 0 and 1 hold a run of nine and where it goes; [full] cells and
   [filled] columns are taken. *)
let crowded ~full ~filled =
  let take n pile names =
    List.filteri (fun i _ -> i < n) names
    |> List.mapi (fun i name -> (pile i, [ up name ]))
  in
  Table.arrange freecell
    ([
       ( Pile.Tableau 0,
         List.map up [ "9S"; "8H"; "7S"; "6H"; "5S"; "4H"; "3S"; "2H"; "AS" ] );
       (Tableau 1, [ up "TD" ]);
     ]
    @ take full (fun i -> Pile.Cell i) [ "KC"; "KD"; "KH"; "KS" ]
    @ take filled
        (fun i -> Pile.Tableau (7 - i))
        [ "QC"; "QD"; "QH"; "QS"; "JC"; "JD" ])

let space_bounds_a_run () =
  let check name expected ~full ~filled =
    match
      ( Table.play (crowded ~full ~filled) (move (Tableau 0) 9 (Tableau 1)),
        expected )
    with
    | Ok _, None -> ()
    | Error (Too_little_space n), Some most -> Alcotest.(check int) name most n
    | Ok _, Some _ -> Alcotest.failf "%s: the run went" name
    | Error e, _ -> Alcotest.failf "%s: %s" name (Table.error_to_string e)
  in
  check "full cells, no column" (Some 1) ~full:4 ~filled:6;
  check "one cell" (Some 2) ~full:3 ~filled:6;
  check "four cells" (Some 5) ~full:0 ~filled:6;
  check "a column" (Some 2) ~full:4 ~filled:5;
  check "two cells, a column" (Some 6) ~full:2 ~filled:5;
  check "a cell, two columns" (Some 8) ~full:3 ~filled:4;
  check "four cells, a column" None ~full:0 ~filled:5

let an_empty_column_moved_to_is_no_help () =
  let t = crowded ~full:4 ~filled:5 in
  refused (Too_little_space 1) t (move (Tableau 0) 2 (Tableau 2));
  let t = play t (move (Tableau 0) 1 (Tableau 2)) in
  Alcotest.(check (list string))
    "one card goes" [ "AS" ]
    (shown (Table.cards t (Tableau 2)))

let lifts_what_could_go () =
  let t = crowded ~full:3 ~filled:6 in
  let lifts cards = Table.lifts t ~from:(Tableau 0) ~cards in
  Alcotest.(check (list bool))
    "none, as many as there is space for, one more"
    [ false; true; true; false ]
    (List.map lifts [ 0; 1; 2; 3 ]);
  let t = Table.arrange freecell [ (Tableau 0, [ up "9D"; up "2S" ]) ] in
  Alcotest.(check bool)
    "not a run" false
    (Table.lifts t ~from:(Tableau 0) ~cards:2);
  Alcotest.(check bool)
    "from a full cell" true
    (Table.lifts (crowded ~full:1 ~filled:0) ~from:(Cell 0) ~cards:1)

let goes_to_a_cell_before_an_empty_column () =
  let t =
    Table.arrange freecell
      [
        (Cell 0, [ up "9D" ]);
        (Tableau 0, [ up "4S"; up "KH" ]);
        (Tableau 1, [ up "8C"; up "7D" ]);
        (Tableau 2, [ up "8S" ]);
      ]
  in
  let goes from cards = Table.destination t ~from ~cards in
  Alcotest.(check (option pile)) "a king" (Some (Cell 1)) (goes (Tableau 0) 1);
  Alcotest.(check (option pile))
    "a seven on an eight" (Some (Tableau 2)) (goes (Tableau 1) 1);
  Alcotest.(check (option pile))
    "a run, to an empty column" (Some (Tableau 3)) (goes (Tableau 1) 2);
  Alcotest.(check (option pile))
    "out of a cell, to a column and no other cell" (Some (Tableau 3))
    (goes (Cell 0) 1)

let drops_from_a_cell () =
  let t =
    Table.arrange freecell
      [ (Cell 2, [ up "2C" ]); (Tableau 0, [ up "9D"; up "AC" ]) ]
  in
  let t = Table.drop_safely t in
  Alcotest.(check (list string)) "the cell" [] (shown (Table.cards t (Cell 2)));
  Alcotest.(check (list string))
    "clubs" [ "AC"; "2C" ]
    (shown (Table.cards t (Foundation 0)))

let column face_down face_up = { Game.Rules.face_down; face_up }

let a_tableau columns : Game.Rules.board =
  Tableau
    {
      columns;
      base = King;
      build = Down_in_alternate_colours;
      run = Down_in_alternate_colours;
      group = Whole_run;
      cells = 0;
      foundations = Built { count = 1; base = Ace; build = Up_in_suit };
    }

let no_stock_for_the_rest () =
  Alcotest.check_raises "a card left"
    (Invalid_argument "Rules.make: no stock for the cards the board leaves")
    (fun () ->
      ignore
        (Game.Rules.make
           ~deck:[ card "AS"; card "2S" ]
           ~board:(a_tableau [ column 0 1 ])
           ~stock:No_stock
          : Game.Rules.t))

(* Spider *)

let spider = Game.Spider.rules Four

(* Another copy of a card. *)
let again name = { Table.card = { (card name) with copy = 1 }; face = Up }
let size t pile = List.length (Table.cards t pile)

let spider_deal () =
  let t = Table.deal spider (number 1) in
  Alcotest.(check (list int))
    "fifty-four cards, one up on each column"
    [ 6; 6; 6; 6; 5; 5; 5; 5; 5; 5 ]
    (List.init 10 (fun i -> size t (Tableau i)));
  Alcotest.(check int) "five rows left" 50 (size t Stock);
  let count suits =
    let deck = (Game.Spider.rules suits).deck in
    let distinct =
      List.sort_uniq String.compare (List.map Card.to_string deck)
    in
    ( List.length deck,
      List.length distinct,
      List.for_all
        (fun a -> List.length (List.filter (Card.equal a) deck) = 1)
        deck )
  in
  List.iter
    (fun (suits, different) ->
      Alcotest.(check (triple int int bool))
        "two packs, each card itself" (104, different, true) (count suits))
    [ (Game.Spider.One, 13); (Two, 26); (Four, 52) ]

let deals_a_row () =
  let t = play (Table.deal spider (number 1)) Draw in
  Alcotest.(check (list int))
    "a card on each column"
    [ 7; 7; 7; 7; 6; 6; 6; 6; 6; 6 ]
    (List.init 10 (fun i -> size t (Tableau i)));
  let t = play (play (play (play t Draw) Draw) Draw) Draw in
  refused Nothing_to_draw t Draw

let no_row_over_an_empty_column () =
  let row = (Pile.Stock, List.init 10 (fun _ -> down "2C")) in
  let t = Table.arrange spider [ row; (Tableau 0, [ up "9D"; up "2S" ]) ] in
  refused Empty_column t Draw;
  (* With no card to spare for them, the columns stay empty. *)
  let t = Table.arrange spider [ row; (Tableau 0, [ up "9D" ]) ] in
  ignore (play t Draw : Table.t)

let builds_on_any_suit_moves_in_one () =
  let t =
    Table.arrange spider
      [
        (Tableau 0, [ up "8H" ]);
        (Tableau 1, [ up "7H"; up "6H" ]);
        (Tableau 2, [ up "7C"; up "6D" ]);
        (Tableau 3, [ again "8H" ]);
      ]
  in
  ignore (play t (move (Tableau 1) 2 (Tableau 0)) : Table.t);
  refused Not_a_run t (move (Tableau 2) 2 (Tableau 0));
  let t = play t (move (Tableau 2) 1 (Tableau 4)) in
  ignore (play t (move (Tableau 2) 1 (Tableau 0)) : Table.t);
  let t =
    Table.arrange spider
      [
        (Tableau 0, [ up "7C" ]);
        (Tableau 1, [ up "7H" ]);
        (Tableau 2, [ up "6H" ]);
      ]
  in
  Alcotest.(check (option pile))
    "its own suit first" (Some (Tableau 1))
    (Table.destination t ~from:(Tableau 2) ~cards:1)

let whole =
  [ "KS"; "QS"; "JS"; "TS"; "9S"; "8S"; "7S"; "6S"; "5S"; "4S"; "3S"; "2S" ]

let a_whole_run_leaves () =
  let t =
    Table.arrange spider
      [
        (Tableau 0, down "9D" :: List.map up whole);
        (Tableau 1, [ up "AS" ]);
        (Tableau 2, [ again "AS" ]);
      ]
  in
  Alcotest.(check int) "not yet" 0 (List.length (Table.safe_drops t));
  refused Does_not_build t (move (Tableau 1) 1 (Foundation 0));
  let t = Table.drop_safely (play t (move (Tableau 1) 1 (Tableau 0))) in
  Alcotest.(check int) "to a foundation" 13 (size t (Foundation 0));
  Alcotest.(check (list string))
    "the card under it turned up" [ "9D" ]
    (shown (Table.cards t (Tableau 0)));
  refused (Cannot_take_from (Foundation 0)) t
    (move (Foundation 0) 1 (Tableau 3));
  Alcotest.(check bool) "not won" false (Table.won t)

(* Pyramid *)

let pyramid = Game.Pyramid.rules

let pyramid_deal () =
  let t = Table.deal pyramid (number 1) in
  let dealt = names (Deal.shuffle (number 1) Card.deck) in
  Alcotest.(check (list string))
    "row by row, all face up" (first 28 dealt)
    (List.concat (List.init 28 (fun i -> shown (Table.cards t (Spot i)))));
  Alcotest.(check int) "the rest" 24 (size t Stock);
  refused Covered t (move (Spot 20) 1 (Foundation 0))

let takes_pairs_off () =
  let t =
    Table.arrange pyramid
      [
        (Spot 15, [ up "6H" ]);
        (Spot 21, [ up "KD" ]);
        (Spot 22, [ up "7C" ]);
        (Spot 23, [ up "8S" ]);
        (Waste, [ up "5D" ]);
      ]
  in
  refused Covered t (move (Spot 15) 1 (Spot 22));
  refused Does_not_build t (move (Spot 22) 1 (Spot 23));
  refused Does_not_build t (move (Spot 22) 1 (Foundation 0));
  Alcotest.(check (option pile))
    "what goes with the eight" (Some Waste)
    (Table.destination t ~from:(Spot 23) ~cards:1);
  let t = play t (move (Spot 21) 1 (Foundation 0)) in
  let t = play t (move (Spot 23) 1 Waste) in
  Alcotest.(check (list int))
    "both are off" [ 0; 0; 3 ]
    [ size t (Spot 23); size t Waste; size t (Foundation 0) ];
  refused (Cannot_take_from (Foundation 0)) t (move (Foundation 0) 1 (Spot 22))

let goes_through_the_stock_three_times () =
  let t = Table.arrange pyramid [ stock_of [ "2C" ]; (Spot 0, [ up "9D" ]) ] in
  let again t = play (play t Draw) Draw in
  let t = play (again (again t)) Draw in
  Alcotest.(check int) "on the waste" 1 (size t Waste);
  refused Nothing_to_draw t Draw

(* TriPeaks *)

let tripeaks = Game.Tripeaks.rules

let tripeaks_deal () =
  let t = Table.deal tripeaks (number 1) in
  let is_up i =
    match Table.cards t (Spot i) with
    | [ { face = Up; _ } ] -> true
    | _ -> false
  in
  Alcotest.(check (list bool))
    "the last row face up"
    (List.init 28 (fun i -> i >= 18))
    (List.init 28 is_up);
  Alcotest.(check (list int))
    "a card to begin on" [ 23; 1 ]
    [ size t Stock; size t Waste ]

let takes_neighbours_off () =
  let t =
    Table.arrange tripeaks
      [
        (Spot 9, [ down "9D" ]);
        (Spot 18, [ up "KH" ]);
        (Spot 19, [ up "QC" ]);
        (Spot 20, [ up "4C" ]);
        (Waste, [ up "AS" ]);
      ]
  in
  refused Does_not_build t (move (Spot 19) 1 Waste);
  refused (Cannot_take_from Waste) t (move Waste 1 (Spot 20));
  let t = play t (move (Spot 18) 1 Waste) in
  Alcotest.(check (list string))
    "a card still on it" [ "(9D)" ]
    (shown (Table.cards t (Spot 9)));
  let t = play t (move (Spot 19) 1 Waste) in
  Alcotest.(check (list string))
    "turned up" [ "9D" ]
    (shown (Table.cards t (Spot 9)));
  Alcotest.(check (list string))
    "king on ace, queen on king" [ "AS"; "KH"; "QC" ]
    (shown (Table.cards t Waste))

let a_spread_is_won_when_off () =
  let t =
    Table.arrange tripeaks [ (Spot 0, [ up "2C" ]); (Waste, [ up "AS" ]) ]
  in
  Alcotest.(check bool) "a card left" false (Table.won t);
  Alcotest.(check bool) "won" true (Table.won (play t (move (Spot 0) 1 Waste)))

(* Every game *)

let every_game =
  [
    ("Klondike", klondike);
    ("Klondike, three", Klondike.rules Three);
    ("FreeCell", freecell);
    ("Spider, one suit", Game.Spider.rules One);
    ("Spider, four", spider);
    ("Pyramid", pyramid);
    ("TriPeaks", tripeaks);
  ]

let nothing_dealt_is_not_won () =
  List.iter
    (fun (name, rules) ->
      Alcotest.(check bool) name false (Table.won (Table.arrange rules [])))
    [
      ("Klondike", klondike);
      ("Spider", spider);
      ("FreeCell", freecell);
      ("Pyramid", pyramid);
      ("TriPeaks", tripeaks);
    ]

(* Whatever is played, each card stays on the table, once; only a board's
   covered cards are face down; and what is offered can be played. *)
let no_card_is_lost () =
  List.iter
    (fun (name, (rules : Game.Rules.t)) ->
      let piles = Game.Rules.piles rules in
      let all = List.sort String.compare (names rules.deck) in
      let on_table t =
        List.concat_map (Table.cards t) piles
        |> List.map (fun (p : Table.placed) -> Card.to_string p.card)
        |> List.sort String.compare
      in
      let moves t =
        let onto from cards =
          List.filter_map
            (fun onto ->
              if Table.takes t ~from ~cards ~onto then
                Some (move from cards onto)
              else None)
            piles
        in
        List.concat_map
          (fun from ->
            List.concat_map (onto from)
              (List.filter
                 (fun cards -> Table.lifts t ~from ~cards)
                 (List.init (size t from) succ)))
          piles
      in
      List.iter
        (fun deal ->
          let random = Random.State.make [| deal |] in
          let rec go n t =
            if not (List.equal String.equal all (on_table t)) then
              Alcotest.failf "%s, deal %d: a card is lost" name deal;
            let choices =
              match Table.play t Draw with
              | Ok _ -> Table.Draw :: moves t
              | Error _ -> moves t
            in
            if n > 0 && not (List.is_empty choices) then
              let i = Random.State.int random (List.length choices) in
              match List.nth_opt choices i with
              | Some choice -> go (n - 1) (Table.drop_safely (play t choice))
              | None -> ()
          in
          go 120 (Table.deal rules (number deal)))
        (List.init 30 succ))
    every_game

let rules_check_their_deal () =
  Alcotest.check_raises "too many cards"
    (Invalid_argument "Rules.make: the board takes more cards than the deck has")
    (fun () ->
      ignore
        (Game.Rules.make
           ~deck:[ card "AS" ]
           ~board:(a_tableau [ column 1 1 ])
           ~stock:(Draw { cards = 1; turns = None })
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
      ( "spider",
        [
          Alcotest.test_case "the deal" `Quick spider_deal;
          Alcotest.test_case "deals a row" `Quick deals_a_row;
          Alcotest.test_case "no row over an empty column" `Quick
            no_row_over_an_empty_column;
          Alcotest.test_case "builds on any suit, moves in one" `Quick
            builds_on_any_suit_moves_in_one;
          Alcotest.test_case "a whole run leaves" `Quick a_whole_run_leaves;
        ] );
      ( "pyramid",
        [
          Alcotest.test_case "the deal" `Quick pyramid_deal;
          Alcotest.test_case "takes pairs off" `Quick takes_pairs_off;
          Alcotest.test_case "goes through the stock three times" `Quick
            goes_through_the_stock_three_times;
        ] );
      ( "tripeaks",
        [
          Alcotest.test_case "the deal" `Quick tripeaks_deal;
          Alcotest.test_case "takes neighbours off" `Quick takes_neighbours_off;
          Alcotest.test_case "won when off" `Quick a_spread_is_won_when_off;
        ] );
      ( "every game",
        [
          Alcotest.test_case "no card is lost" `Quick no_card_is_lost;
          Alcotest.test_case "not won before it is dealt" `Quick
            nothing_dealt_is_not_won;
        ] );
      ( "freecell",
        [
          Alcotest.test_case "the deal" `Quick freecell_deal;
          Alcotest.test_case "a cell holds one card" `Quick
            a_cell_holds_one_card;
          Alcotest.test_case "space bounds a run" `Quick space_bounds_a_run;
          Alcotest.test_case "the column moved to is no help" `Quick
            an_empty_column_moved_to_is_no_help;
          Alcotest.test_case "lifts what could go" `Quick lifts_what_could_go;
          Alcotest.test_case "a cell before an empty column" `Quick
            goes_to_a_cell_before_an_empty_column;
          Alcotest.test_case "drops from a cell" `Quick drops_from_a_cell;
          Alcotest.test_case "no stock for the rest" `Quick
            no_stock_for_the_rest;
        ] );
    ]
