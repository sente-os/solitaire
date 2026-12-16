module Piles = Map.Make (Pile)

type face = Up | Down
type placed = { card : Card.t; face : face }

(* Each pile's cards from the top card down, as moves take and give them there. *)
type t = { rules : Rules.t; piles : placed list Piles.t; drawn : int }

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

let arrange rules given =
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
    | Some waste, Draw n -> Int.min n (List.length waste)
    | None, Draw _ -> 0
  in
  { rules; piles; drawn }

let deal (rules : Rules.t) number =
  let columns =
    Array.of_list
      (List.map
         (fun ({ face_down; face_up } : Rules.column) ->
           (face_down, face_down + face_up, ref []))
         rules.tableau.columns)
  in
  (* Round by round, a card to each column still short, as cards are dealt by
     hand: Klondike's first round gives every column its bottom card. *)
  let rec round cards =
    let cards, dealt =
      Array.fold_left
        (fun (cards, dealt) (_, size, column) ->
          match cards with
          | card :: rest when List.length !column < size ->
              column := card :: !column;
              (rest, true)
          | _ -> (cards, dealt))
        (cards, false) columns
    in
    if dealt then round cards else cards
  in
  let stock = round (Deal.shuffle number rules.deck) in
  let face_from_bottom face_down column =
    List.rev
      (List.mapi
         (fun i card -> { card; face = (if i < face_down then Down else Up) })
         (List.rev column))
  in
  let piles, _ =
    Array.fold_left
      (fun (piles, i) (face_down, _, column) ->
        ( Piles.add (Pile.Tableau i) (face_from_bottom face_down !column) piles,
          i + 1 ))
      (empty rules, 0)
      columns
  in
  let piles =
    Piles.add Pile.Stock
      (List.map (fun card -> { card; face = Down }) stock)
      piles
  in
  { rules; piles; drawn = 0 }

type move = Draw | Move of { from : Pile.t; cards : int; onto : Pile.t }

type error =
  | No_such_pile of Pile.t
  | Same_pile
  | Nothing_to_draw
  | Cannot_take_from of Pile.t
  | Cannot_put_on of Pile.t
  | One_at_a_time
  | Too_few_cards
  | Face_down
  | Not_a_run
  | Does_not_build

let error_to_string = function
  | No_such_pile pile -> "this game has no " ^ Pile.to_string pile
  | Same_pile -> "the cards are already there"
  | Nothing_to_draw -> "the stock and the waste are empty"
  | Cannot_take_from pile ->
      "cards are not taken from the " ^ Pile.to_string pile
  | Cannot_put_on pile -> "cards are not put on the " ^ Pile.to_string pile
  | One_at_a_time -> "only one card moves there at a time"
  | Too_few_cards -> "the pile has fewer cards than that"
  | Face_down -> "a card is face down"
  | Not_a_run -> "the cards are not in sequence"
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
  | Up_in_suit -> Card.same_suit on card && Card.follows card.rank on.rank

let takes_on_empty (base : Rules.base) (card : Card.t) =
  match (base, card.rank) with
  | King, King | Ace, Ace -> true
  | (King | Ace), _ -> false

(* The run, from its bottom card up, keeps the build between each card and the
   one it lies on. *)
let rec is_run build = function
  | below :: (above :: _ as rest) ->
      builds build ~on:below.card above.card && is_run build rest
  | [ _ ] | [] -> true

let draw t =
  match t.rules.stock with
  | Draw n -> (
      let* stock = pile t Pile.Stock in
      let* waste = pile t Pile.Waste in
      match (stock, waste) with
      | [], [] -> Error Nothing_to_draw
      | [], waste ->
          let stock =
            List.rev_map (fun placed -> { placed with face = Down }) waste
          in
          Ok
            {
              t with
              piles =
                t.piles |> Piles.add Pile.Stock stock |> Piles.add Pile.Waste [];
              drawn = 0;
            }
      | stock, waste ->
          let drawn = Int.min n (List.length stock) in
          let rec turn n stock waste =
            match stock with
            | placed :: rest when n > 0 ->
                turn (n - 1) rest ({ placed with face = Up } :: waste)
            | _ -> (stock, waste)
          in
          let stock, waste = turn n stock waste in
          Ok
            {
              t with
              piles =
                t.piles |> Piles.add Pile.Stock stock
                |> Piles.add Pile.Waste waste;
              drawn;
            })

let rec split n cards =
  if n = 0 then Some ([], cards)
  else
    match cards with
    | [] -> None
    | card :: rest ->
        Option.map
          (fun (taken, left) -> (card :: taken, left))
          (split (n - 1) rest)

let move t ~from ~cards:count ~onto =
  let* () = if Pile.equal from onto then Error Same_pile else Ok () in
  let* source = pile t from in
  let* target = pile t onto in
  let* () =
    match from with
    | Stock -> Error (Cannot_take_from from)
    | Waste | Foundation _ -> if count > 1 then Error One_at_a_time else Ok ()
    | Tableau _ -> Ok ()
  in
  let* base, build =
    match onto with
    | Stock | Waste -> Error (Cannot_put_on onto)
    | Foundation _ ->
        if count > 1 then Error One_at_a_time
        else Ok (t.rules.foundations.base, t.rules.foundations.build)
    | Tableau _ -> Ok (t.rules.tableau.base, t.rules.tableau.build)
  in
  let* taken, left =
    match split count source with
    | Some ((_ :: _, _) as split) -> Ok split
    | Some ([], _) | None -> Error Too_few_cards
  in
  let* () =
    if
      List.for_all
        (fun placed -> match placed.face with Up -> true | Down -> false)
        taken
    then Ok ()
    else Error Face_down
  in
  let run = List.rev taken in
  let* () =
    if is_run t.rules.tableau.build run then Ok () else Error Not_a_run
  in
  let* () =
    match (run, target) with
    | bottom :: _, [] ->
        if takes_on_empty base bottom.card then Ok () else Error Does_not_build
    | bottom :: _, { card = on; face = Up } :: _ ->
        if builds build ~on bottom.card then Ok () else Error Does_not_build
    | _ :: _, { face = Down; _ } :: _ -> Error Does_not_build
    | [], _ -> assert false (* split refused taking no card above *)
  in
  let left =
    match (from, left) with
    | Tableau _, ({ face = Down; _ } as top) :: rest ->
        { top with face = Up } :: rest
    | Tableau _, ([] | { face = Up; _ } :: _)
    | (Stock | Waste | Foundation _), _ ->
        left
  in
  let drawn =
    match from with
    | Waste -> Int.max 0 (t.drawn - count)
    | Stock | Foundation _ | Tableau _ -> t.drawn
  in
  Ok
    {
      t with
      piles = t.piles |> Piles.add from left |> Piles.add onto (taken @ target);
      drawn;
    }

let play t = function
  | Draw -> draw t
  | Move { from; cards; onto } -> move t ~from ~cards ~onto

let won t =
  let on_foundations =
    Piles.fold
      (fun pile cards n ->
        match pile with
        | Pile.Foundation _ -> n + List.length cards
        | Stock | Waste | Tableau _ -> n)
      t.piles 0
  in
  on_foundations = List.length t.rules.deck

let destination t ~from ~cards =
  let takes onto = Result.is_ok (move t ~from ~cards ~onto) in
  let piles = Rules.piles t.rules in
  let foundations =
    List.filter
      (function
        | Pile.Foundation _ -> true | Stock | Waste | Tableau _ -> false)
      piles
  and tableau, empty =
    List.partition
      (fun pile ->
        match Piles.find_opt pile t.piles with
        | Some (_ :: _) -> true
        | Some [] | None -> false)
      (List.filter
         (function
           | Pile.Tableau _ -> true | Stock | Waste | Foundation _ -> false)
         piles)
  in
  List.find_opt takes (foundations @ tableau @ empty)

(* How high the foundations of a suit are built: the card a lower card of the
   other colour waits for. *)
let built t (suit : Card.suit) =
  Piles.fold
    (fun pile cards highest ->
      match (pile, cards) with
      | Pile.Foundation _, { card; _ } :: _
        when Card.same_suit card { card with suit } ->
          Int.max highest (Card.rank_to_int card.rank)
      | (Pile.Foundation _ | Stock | Waste | Tableau _), _ -> highest)
    t.piles 0

let is_safe t (card : Card.t) =
  let rank = Card.rank_to_int card.rank in
  rank <= 2
  ||
  match t.rules.tableau.build with
  | Down_in_alternate_colours ->
      let others : Card.suit list =
        match Card.colour card with
        | Red -> [ Clubs; Spades ]
        | Black -> [ Diamonds; Hearts ]
      in
      List.for_all (fun suit -> built t suit >= rank - 1) others
  | Up_in_suit -> false

let safe_drop t =
  let up from =
    match Piles.find_opt from t.piles with
    | Some ({ card; face = Up } :: _) when is_safe t card -> (
        match destination t ~from ~cards:1 with
        | Some (Pile.Foundation _ as onto) ->
            Result.to_option (move t ~from ~cards:1 ~onto)
        | Some (Stock | Waste | Tableau _) | None -> None)
    | Some _ | None -> None
  in
  let sources =
    List.filter
      (function
        | Pile.Waste | Tableau _ -> true | Stock | Foundation _ -> false)
      (Rules.piles t.rules)
  in
  List.find_map up sources

let rec safe_drops t =
  match safe_drop t with Some next -> next :: safe_drops next | None -> []

let drop_safely t =
  match List.rev (safe_drops t) with last :: _ -> last | [] -> t
