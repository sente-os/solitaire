let rules =
  Rules.make ~deck:Card.deck
    ~board:
      (Tableau
         {
           columns =
             List.init 8 (fun i ->
                 { Rules.face_down = 0; face_up = (if i < 4 then 7 else 6) });
           base = Any_card;
           build = Down_in_alternate_colours;
           run = Down_in_alternate_colours;
           group = By_free_space;
           cells = 4;
           foundations = Built { count = 4; base = Ace; build = Up_in_suit };
         })
    ~stock:No_stock
