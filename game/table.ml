module Piles = Map.Make (Pile)

type face = Up | Down
type placed = { card : Card.t; face : face }

(* Each pile's cards from the top card down, as moves take and give them there;
   how many of the waste's were last drawn; and how often the waste was turned
   back over. *)
type t = {
  rules : Rules.t;
  piles : placed list Piles.t;
  drawn : int;
  turned : int;
}

let empty rules =
  List.fold_left
    (fun piles pile -> Piles.add pile [] piles)
    Piles.empty (Rules.piles rules)

let rules t = t.rules
let drawn t = t.drawn

let cards t pile =
  match Piles.find_opt pile t.piles with
  | Some cards -> List.rev cards
  | None -> []

let arrange (rules : Rules.t) given =
  let piles =
    List.fold_left
      (fun piles (pile, cards) ->
        if not (Piles.mem pile piles) then
          invalid_arg ("Table.arrange: no " ^ Pile.to_string pile);
        Piles.add pile (List.rev cards) piles)
      (empty rules) given
  in
  let drawn =
    match (Piles.find_opt Pile.Waste piles, rules.stock) with
    | Some waste, Draw { cards; turns = _ } -> Int.min cards (List.length waste)
    | Some _, (No_stock | Deal_a_row) | None, _ -> 0
  in
  { rules; piles; drawn; turned = 0 }

type move = Draw | Move of { from : Pile.t; cards : int; onto : Pile.t }

type error =
  | No_such_pile of Pile.t
  | Same_pile
  | Nothing_to_draw
  | Empty_column
  | Cannot_take_from of Pile.t
  | Cannot_put_on of Pile.t
  | One_at_a_time
  | Too_few_cards
  | Face_down
  | Covered
  | Not_a_run
  | Too_little_space of int
  | Does_not_build

let error_to_string = function
  | No_such_pile pile -> "this game has no " ^ Pile.to_string pile
  | Same_pile -> "the cards are already there"
  | Nothing_to_draw -> "there is nothing left to draw"
  | Empty_column -> "a column is empty"
  | Cannot_take_from pile ->
      "cards are not taken from the " ^ Pile.to_string pile
  | Cannot_put_on pile -> "cards are not put on the " ^ Pile.to_string pile
  | One_at_a_time -> "only one card moves there at a time"
  | Too_few_cards -> "the pile has fewer cards than that"
  | Face_down -> "a card is face down"
  | Covered -> "other cards lie on the card"
  | Not_a_run -> "the cards are not in sequence"
  | Too_little_space n ->
      "there is only space to move " ^ Int.to_string n ^ " at once"
  | Does_not_build -> "the card does not go there"

let ( let* ) = Result.bind

let pile t pile =
  match Piles.find_opt pile t.piles with
  | Some cards -> Ok cards
  | None -> Error (No_such_pile pile)

let builds (build : Rules.build) ~on (card : Card.t) =
  match build with
  | Down_in_alternate_colours ->
      (match (Card.colour on, Card.colour card) with
        | Red, Black | Black, Red -> true
        | Red, Red | Black, Black -> false)
      && Card.follows on.rank card.rank
  | Down_in_suit -> Card.same_suit on card && Card.follows on.rank card.rank
  | Down_in_any_suit -> Card.follows on.rank card.rank
  | Up_in_suit -> Card.same_suit on card && Card.follows card.rank on.rank

let takes_on_empty (base : Rules.base) (card : Card.t) =
  match (base, card.rank) with
  | Any_card, _ | King, King | Ace, Ace -> true
  | (King | Ace), _ -> false

(* The run, from its bottom card up, keeps the build between each card and the
   one it lies on. *)
let rec is_run build = function
  | below :: (above :: _ as rest) ->
      builds build ~on:below.card above.card && is_run build rest
  | [ _ ] | [] -> true

let is_up placed = match placed.face with Up -> true | Down -> false

let is_empty t pile =
  match Piles.find_opt pile t.piles with
  | Some [] -> true
  | Some (_ :: _) | None -> false

let is_covered t spread spot =
  List.exists (fun pile -> not (is_empty t pile)) (Rules.covering spread spot)

(* The table with the cards turned up that nothing lies on any more. *)
let uncover t (spread : Rules.spread) =
  let piles, _ =
    List.fold_left
      (fun (piles, i) spot ->
        let turn = function
          | Some [ placed ] when not (is_covered t spread spot) ->
              Some [ { placed with face = Up } ]
          | cards -> cards
        in
        (Piles.update (Spot i) turn piles, i + 1))
      (t.piles, 0) spread.spots
  in
  { t with piles }

(* How many cards go from a tableau pile to another at once, [onto] if it is
   given. With [n] empty cells, n + 1 go there one at a time, and each other
   empty column doubles that: half of them wait on it while the rest go. *)
let most_at_once ?onto t (tableau : Rules.tableau) =
  match tableau.group with
  | Whole_run -> Int.max_int
  | By_free_space ->
      let cells, columns =
        List.fold_left
          (fun (cells, columns) pile ->
            match (pile : Pile.t) with
            | Cell _ when is_empty t pile -> (cells + 1, columns)
            | Tableau _
              when is_empty t pile
                   && not (Option.fold ~none:false ~some:(Pile.equal pile) onto)
              ->
                (cells, columns + 1)
            | Stock | Waste | Cell _ | Foundation _ | Spot _ | Tableau _ ->
                (cells, columns))
          (0, 0) (Rules.piles t.rules)
      in
      let columns =
        match tableau.base with Any_card -> columns | King | Ace -> 0
      in
      (cells + 1) * Int.shift_left 1 columns

(* The stock's cards onto the waste, or the waste back over. *)
let turn t ~cards ~turns =
  let* stock = pile t Pile.Stock in
  let* waste = pile t Pile.Waste in
  let with_both stock waste =
    t.piles |> Piles.add Pile.Stock stock |> Piles.add Pile.Waste waste
  in
  let may_turn =
    Option.fold ~none:true ~some:(fun turns -> t.turned < turns) turns
  in
  match (stock, waste) with
  | [], waste when List.is_empty waste || not may_turn -> Error Nothing_to_draw
  | [], waste ->
      let stock =
        List.rev_map (fun placed -> { placed with face = Down }) waste
      in
      Ok { t with piles = with_both stock []; drawn = 0; turned = t.turned + 1 }
  | stock, waste ->
      let drawn = Int.min cards (List.length stock) in
      let turned =
        List.take drawn stock
        |> List.rev_map (fun placed -> { placed with face = Up })
      in
      Ok
        {
          t with
          piles = with_both (List.drop drawn stock) (turned @ waste);
          drawn;
        }

let deal_a_row t =
  let columns =
    Piles.bindings t.piles
    |> List.filter (fun (pile, _) ->
        match (pile : Pile.t) with
        | Tableau _ -> true
        | Stock | Waste | Cell _ | Foundation _ | Spot _ -> false)
  in
  let* stock = pile t Pile.Stock in
  let is_bare (_, cards) = List.is_empty cards
  and can_spare (_, cards) = List.compare_length_with cards 1 > 0 in
  if List.is_empty stock then Error Nothing_to_draw
  else if List.exists is_bare columns && List.exists can_spare columns then
    Error Empty_column
  else
    let rec deal piles stock columns =
      match (stock, columns) with
      | placed :: stock, (column, cards) :: columns ->
          deal
            (Piles.add column ({ placed with face = Up } :: cards) piles)
            stock columns
      | stock, _ -> Piles.add Pile.Stock stock piles
    in
    Ok { t with piles = deal t.piles stock columns }

let draw t =
  match t.rules.stock with
  | No_stock -> Error (No_such_pile Stock)
  | Draw { cards; turns } -> turn t ~cards ~turns
  | Deal_a_row -> deal_a_row t

(* A column's cards, the top one first, of those it is dealt, the bottom one
   first. *)
let column_of ~face_down cards =
  List.rev
    (List.mapi
       (fun i card -> { card; face = (if i < face_down then Down else Up) })
       cards)

(* The piles of the columns dealt round by round, a card to each still short, as
   cards are dealt by hand: Klondike's first round gives every column its bottom
   card. And the cards left. *)
let deal_columns (columns : Rules.column list) cards =
  let rec round dealt cards =
    let left, next =
      List.fold_left_map
        (fun cards ((column : Rules.column), held) ->
          match cards with
          | card :: rest
            when List.length held < column.face_down + column.face_up ->
              (rest, (column, card :: held))
          | cards -> (cards, (column, held)))
        cards dealt
    in
    if List.compare_lengths left cards = 0 then (dealt, cards)
    else round next left
  in
  let dealt, left =
    round (List.map (fun column -> (column, [])) columns) cards
  in
  ( List.mapi
      (fun i ((column : Rules.column), held) ->
        (Pile.Tableau i, column_of ~face_down:column.face_down (List.rev held)))
      dealt,
    left )

let deal (rules : Rules.t) number =
  let cards = Deal.shuffle number rules.deck in
  let dealt, left =
    match rules.board with
    | Tableau { columns; _ } -> deal_columns columns cards
    | Spread { spots; covered; _ } ->
        let face = match covered with `Face_up -> Up | `Face_down -> Down in
        let count = List.length spots in
        ( List.mapi
            (fun i card -> (Pile.Spot i, [ { card; face } ]))
            (List.take count cards),
          List.drop count cards )
  in
  let stock =
    match rules.stock with
    | No_stock -> []
    | Draw _ | Deal_a_row ->
        [ (Pile.Stock, List.map (fun card -> { card; face = Down }) left) ]
  in
  let t =
    {
      rules;
      piles =
        List.fold_left
          (fun piles (pile, cards) -> Piles.add pile cards piles)
          (empty rules) (dealt @ stock);
      drawn = 0;
      turned = 0;
    }
  in
  match rules.board with
  | Tableau _ -> t
  | Spread ({ taken; _ } as spread) -> (
      let t = uncover t spread in
      match taken with
      | By_pairs _ -> t
      | By_neighbours -> Result.value (draw t) ~default:t)

(* The top [count] cards of [from], from the top card down, and those left, in a
   tableau. *)
let take t (tableau : Rules.tableau) ~from count =
  let* source = pile t from in
  let one = if count > 1 then Error One_at_a_time else Ok () in
  let* () =
    match (from, tableau.foundations) with
    | Stock, _ | Foundation _, Runs _ -> Error (Cannot_take_from from)
    | (Waste | Cell _ | Spot _), _ | Foundation _, Built _ -> one
    | Tableau _, _ -> Ok ()
  in
  if count < 1 || List.compare_length_with source count < 0 then
    Error Too_few_cards
  else
    let taken = List.take count source in
    if not (List.for_all is_up taken) then Error Face_down
    else if is_run tableau.run (List.rev taken) then
      Ok (taken, List.drop count source)
    else Error Not_a_run

let build_on t (tableau : Rules.tableau) ~from ~cards:count ~onto =
  let* target = pile t onto in
  let* () =
    match (onto, tableau.foundations) with
    | (Stock | Waste | Spot _), _ -> Error (Cannot_put_on onto)
    | Cell _, _ | Foundation _, Built _ ->
        if count > 1 then Error One_at_a_time else Ok ()
    | Foundation _, Runs _ | Tableau _, _ -> Ok ()
  in
  let* taken, left = take t tableau ~from count in
  let goes (bottom : Card.t) =
    let by base build =
      match target with
      | [] -> takes_on_empty base bottom
      | { card = on; face = Up } :: _ -> builds build ~on bottom
      | { face = Down; _ } :: _ -> false
    in
    match (onto, tableau.foundations) with
    | (Stock | Waste | Spot _), _ -> false
    | Cell _, _ -> List.is_empty target
    | Foundation _, Built { base; build; count = _ } -> by base build
    | Foundation _, Runs _ ->
        (* A run of as many from a king ends at its ace. *)
        List.is_empty target && takes_on_empty King bottom
        && count = Card.rank_to_int King
    | Tableau _, _ -> by tableau.base tableau.build
  in
  let* () =
    match List.rev taken with
    | bottom :: _ when goes bottom.card -> Ok ()
    | _ -> Error Does_not_build
  in
  let* () =
    let most = most_at_once ~onto t tableau in
    match onto with
    | Tableau _ when count > most -> Error (Too_little_space most)
    | Stock | Waste | Cell _ | Foundation _ | Spot _ | Tableau _ -> Ok ()
  in
  let left =
    match (from, left) with
    | Tableau _, ({ face = Down; _ } as top) :: rest ->
        { top with face = Up } :: rest
    | Tableau _, ([] | { face = Up; _ } :: _)
    | (Stock | Waste | Cell _ | Foundation _ | Spot _), _ ->
        left
  in
  let drawn =
    match from with
    | Waste -> Int.max 0 (t.drawn - count)
    | Stock | Cell _ | Foundation _ | Spot _ | Tableau _ -> t.drawn
  in
  Ok
    {
      t with
      piles = t.piles |> Piles.add from left |> Piles.add onto (taken @ target);
      drawn;
    }

(* The top card of [from], a pile of a spread's game, and those left, if it can
   be taken off. *)
let take_off t (spread : Rules.spread) from =
  let* source = pile t from in
  let* () =
    match (from, spread.taken) with
    | (Stock | Cell _ | Foundation _ | Tableau _), _ | Waste, By_neighbours ->
        Error (Cannot_take_from from)
    | Waste, By_pairs _ -> Ok ()
    | Spot i, _ -> (
        match List.nth_opt spread.spots i with
        | Some spot when is_covered t spread spot -> Error Covered
        | Some _ | None -> Ok ())
  in
  match source with
  | [] -> Error Too_few_cards
  | { face = Down; _ } :: _ -> Error Face_down
  | top :: left -> Ok (top, left)

let take_onto t (spread : Rules.spread) ~from ~cards ~onto =
  let* () = if cards > 1 then Error One_at_a_time else Ok () in
  let* () = if cards < 1 then Error Too_few_cards else Ok () in
  let* target = pile t onto in
  let* taken, left = take_off t spread from in
  let rank placed = Card.rank_to_int placed.card.Card.rank in
  let* piles =
    match (spread.taken, onto) with
    | By_neighbours, Waste -> (
        match target with
        | on :: _
          when let apart = Int.abs (rank on - rank taken) in
               apart = 1 || apart = Card.rank_to_int King - 1 ->
            Ok
              (t.piles |> Piles.add from left
              |> Piles.add onto (taken :: target))
        | _ -> Error Does_not_build)
    | By_pairs sum, Foundation _ ->
        if rank taken = sum then
          Ok (t.piles |> Piles.add from left |> Piles.add onto (taken :: target))
        else Error Does_not_build
    | By_pairs sum, (Waste | Spot _) ->
        let* other, under = take_off t spread onto in
        let* off = pile t (Foundation 0) in
        if rank taken + rank other = sum then
          Ok
            (t.piles |> Piles.add from left |> Piles.add onto under
            |> Piles.add (Pile.Foundation 0) (taken :: other :: off))
        else Error Does_not_build
    | By_neighbours, (Stock | Cell _ | Foundation _ | Spot _ | Tableau _)
    | By_pairs _, (Stock | Cell _ | Tableau _) ->
        Error (Cannot_put_on onto)
  in
  Ok (uncover { t with piles } spread)

let move t ~from ~cards ~onto =
  if Pile.equal from onto then Error Same_pile
  else
    match t.rules.board with
    | Tableau tableau -> build_on t tableau ~from ~cards ~onto
    | Spread spread -> take_onto t spread ~from ~cards ~onto

let play t = function
  | Draw -> draw t
  | Move { from; cards; onto } -> move t ~from ~cards ~onto

let lifts t ~from ~cards =
  match t.rules.board with
  | Tableau tableau ->
      Result.is_ok (take t tableau ~from cards)
      && cards <= most_at_once t tableau
  | Spread spread -> cards = 1 && Result.is_ok (take_off t spread from)

let takes t ~from ~cards ~onto = Result.is_ok (move t ~from ~cards ~onto)

let won t =
  let lie on =
    Piles.fold
      (fun pile cards n -> if on pile then n + List.length cards else n)
      t.piles 0
  in
  match t.rules.board with
  | Tableau _ ->
      lie (function
        | Foundation _ -> true
        | Stock | Waste | Cell _ | Spot _ | Tableau _ -> false)
      = List.length t.rules.deck
  | Spread _ ->
      (* Nor is a table won that has no cards, as before the first deal. *)
      lie (function
        | Spot _ -> true
        | Stock | Waste | Cell _ | Foundation _ | Tableau _ -> false)
      = 0
      && lie (fun _ -> true) > 0

let destination t ~from ~cards =
  (* On its own suit, where that is more than the build asks, so that they move
     on together. A cell before an empty column, which is worth more: it takes
     a run. *)
  let runs_on onto =
    match (t.rules.board, Piles.find_opt onto t.piles) with
    | Tableau { run; _ }, Some (on :: _) -> (
        match
          List.drop
            (Int.max 0 (cards - 1))
            (Option.value ~default:[] (Piles.find_opt from t.piles))
        with
        | bottom :: _ -> builds run ~on:on.card bottom.card
        | [] -> false)
    | (Tableau _ | Spread _), _ -> false
  in
  let order onto =
    match ((onto : Pile.t), from) with
    | Foundation _, _ -> Some 0
    | (Waste | Spot _), _ -> Some 1
    | Tableau _, _ ->
        Some (if runs_on onto then 1 else if is_empty t onto then 4 else 2)
    | Cell _, (Waste | Foundation _ | Spot _ | Tableau _) -> Some 3
    | Cell _, (Cell _ | Stock) | Stock, _ -> None
  in
  let piles = Rules.piles t.rules in
  List.find_map
    (fun rank ->
      List.find_opt
        (fun onto ->
          Option.equal Int.equal (order onto) (Some rank)
          && takes t ~from ~cards ~onto)
        piles)
    [ 0; 1; 2; 3; 4 ]

(* How high the foundations of a suit are built: the card a lower card of the
   other colour waits for. *)
let built t (suit : Card.suit) =
  Piles.fold
    (fun pile cards highest ->
      match (pile, cards) with
      | Pile.Foundation _, { card; _ } :: _
        when Card.same_suit card { card with suit } ->
          Int.max highest (Card.rank_to_int card.rank)
      | (Pile.Foundation _ | Stock | Waste | Cell _ | Spot _ | Tableau _), _ ->
          highest)
    t.piles 0

let is_safe t (build : Rules.build) (card : Card.t) =
  let rank = Card.rank_to_int card.rank in
  rank <= 2
  ||
  match build with
  | Down_in_alternate_colours ->
      let others : Card.suit list =
        match Card.colour card with
        | Red -> [ Clubs; Spades ]
        | Black -> [ Diamonds; Hearts ]
      in
      List.for_all (fun suit -> built t suit >= rank - 1) others
  | Down_in_suit | Down_in_any_suit | Up_in_suit -> false

let safe_drop t =
  (* To the first foundation that takes so many of the pile's cards. *)
  let up ~from ~cards =
    List.find_map
      (fun onto ->
        match (onto : Pile.t) with
        | Foundation _ -> Result.to_option (move t ~from ~cards ~onto)
        | Stock | Waste | Cell _ | Spot _ | Tableau _ -> None)
      (Rules.piles t.rules)
  in
  match t.rules.board with
  | Spread _ -> None
  | Tableau { foundations = Runs _; _ } ->
      List.find_map
        (fun from ->
          match (from : Pile.t) with
          | Tableau _ -> up ~from ~cards:(Card.rank_to_int King)
          | Stock | Waste | Cell _ | Foundation _ | Spot _ -> None)
        (Rules.piles t.rules)
  | Tableau { foundations = Built _; build; _ } ->
      List.find_map
        (fun from ->
          match ((from : Pile.t), Piles.find_opt from t.piles) with
          | (Waste | Cell _ | Tableau _), Some ({ card; face = Up } :: _)
            when is_safe t build card ->
              up ~from ~cards:1
          | (Stock | Waste | Cell _ | Foundation _ | Spot _ | Tableau _), _ ->
              None)
        (Rules.piles t.rules)

let rec safe_drops t =
  match safe_drop t with Some next -> next :: safe_drops next | None -> []

let drop_safely t =
  match List.rev (safe_drops t) with last :: _ -> last | [] -> t
