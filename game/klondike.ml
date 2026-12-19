type draw = One | Three

let rules draw =
  Rules.make ~deck:Card.deck
    ~board:
      (Tableau
         {
           columns = List.init 7 (fun i -> { Rules.face_down = i; face_up = 1 });
           base = King;
           build = Down_in_alternate_colours;
           run = Down_in_alternate_colours;
           group = Whole_run;
           cells = 0;
           foundations = Built { count = 4; base = Ace; build = Up_in_suit };
         })
    ~stock:
      (Draw { cards = (match draw with One -> 1 | Three -> 3); turns = None })
