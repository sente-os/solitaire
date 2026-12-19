let rules =
  Rules.make ~deck:Card.deck
    ~board:
      (Spread
         {
           spots =
             List.concat
               (List.init 7 (fun row ->
                    List.init (row + 1) (fun i ->
                        { Rules.row; half = 6 - row + (2 * i) })));
           covered = `Face_up;
           taken = By_pairs 13;
         })
    ~stock:(Draw { cards = 1; turns = Some 2 })
