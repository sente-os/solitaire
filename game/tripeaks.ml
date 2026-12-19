let rules =
  let row row halves = List.map (fun half -> { Rules.row; half }) halves in
  Rules.make ~deck:Card.deck
    ~board:
      (Spread
         {
           spots =
             row 0 [ 3; 9; 15 ]
             @ row 1 [ 2; 4; 8; 10; 14; 16 ]
             @ row 2 [ 1; 3; 5; 7; 9; 11; 13; 15; 17 ]
             @ row 3 (List.init 10 (fun i -> 2 * i));
           covered = `Face_down;
           taken = By_neighbours;
         })
    ~stock:(Draw { cards = 1; turns = Some 0 })
