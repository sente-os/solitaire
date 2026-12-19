type suits = One | Two | Four

let rules suits =
  let suits : Card.suit list =
    match suits with
    | One -> [ Spades ]
    | Two -> [ Spades; Hearts ]
    | Four -> [ Clubs; Diamonds; Hearts; Spades ]
  in
  (* Eight suits' worth of cards, whichever they are. *)
  let eight =
    List.concat (List.init (8 / List.length suits) (fun _ -> suits))
  in
  Rules.make ~deck:(Card.of_suits eight)
    ~board:
      (Tableau
         {
           columns =
             List.init 10 (fun i ->
                 { Rules.face_down = (if i < 4 then 5 else 4); face_up = 1 });
           base = Any_card;
           build = Down_in_any_suit;
           run = Down_in_suit;
           group = Whole_run;
           cells = 0;
           foundations = Runs 8;
         })
    ~stock:Deal_a_row
