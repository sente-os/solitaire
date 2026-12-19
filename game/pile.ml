type t =
  | Stock
  | Waste
  | Cell of int
  | Foundation of int
  | Spot of int
  | Tableau of int

let order = function
  | Stock -> (0, 0)
  | Waste -> (1, 0)
  | Cell i -> (2, i)
  | Foundation i -> (3, i)
  | Spot i -> (4, i)
  | Tableau i -> (5, i)

let compare a b =
  let kind_a, index_a = order a and kind_b, index_b = order b in
  match Int.compare kind_a kind_b with
  | 0 -> Int.compare index_a index_b
  | other -> other

let equal a b = compare a b = 0

let to_string = function
  | Stock -> "stock"
  | Waste -> "waste"
  | Cell i -> "cell " ^ Int.to_string i
  | Foundation i -> "foundation " ^ Int.to_string i
  | Spot i -> "spot " ^ Int.to_string i
  | Tableau i -> "tableau " ^ Int.to_string i
