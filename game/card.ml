type suit = Clubs | Diamonds | Hearts | Spades

type rank =
  | Ace
  | Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine
  | Ten
  | Jack
  | Queen
  | King

type colour = Red | Black
type t = { rank : rank; suit : suit; copy : int }

let colour t =
  match t.suit with Diamonds | Hearts -> Red | Clubs | Spades -> Black

let rank_to_int = function
  | Ace -> 1
  | Two -> 2
  | Three -> 3
  | Four -> 4
  | Five -> 5
  | Six -> 6
  | Seven -> 7
  | Eight -> 8
  | Nine -> 9
  | Ten -> 10
  | Jack -> 11
  | Queen -> 12
  | King -> 13

let suit_equal a b =
  match (a, b) with
  | Clubs, Clubs | Diamonds, Diamonds | Hearts, Hearts | Spades, Spades -> true
  | (Clubs | Diamonds | Hearts | Spades), _ -> false

let equal a b =
  rank_to_int a.rank = rank_to_int b.rank
  && suit_equal a.suit b.suit && a.copy = b.copy

let same_suit a b = suit_equal a.suit b.suit
let follows a b = rank_to_int a = rank_to_int b + 1

let ranks =
  [
    Ace; Two; Three; Four; Five; Six; Seven; Eight; Nine; Ten; Jack; Queen; King;
  ]

let of_suits suits =
  let copies =
    List.mapi
      (fun i suit ->
        let before = List.take i suits in
        (suit, List.length (List.filter (suit_equal suit) before)))
      suits
  in
  List.concat_map
    (fun rank -> List.map (fun (suit, copy) -> { rank; suit; copy }) copies)
    ranks

let deck = of_suits [ Clubs; Diamonds; Hearts; Spades ]

let to_string t =
  let rank =
    match t.rank with
    | Ace -> "A"
    | Two -> "2"
    | Three -> "3"
    | Four -> "4"
    | Five -> "5"
    | Six -> "6"
    | Seven -> "7"
    | Eight -> "8"
    | Nine -> "9"
    | Ten -> "T"
    | Jack -> "J"
    | Queen -> "Q"
    | King -> "K"
  in
  let suit =
    match t.suit with
    | Clubs -> "C"
    | Diamonds -> "D"
    | Hearts -> "H"
    | Spades -> "S"
  in
  rank ^ suit
