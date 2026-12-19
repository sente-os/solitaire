(* The cards' faces: a deck of scripts/cards.sh's or scripts/decks.sh's,
   each in its folder under decks/, a face a card, and how tall its cards are
   to their width. *)

type t = {
  name : string;
  folder : string;
  aspect : float;  (** A card's height to its width. *)
}

let made folder (name, files, aspect) =
  { name; folder = Filename.concat folder files; aspect }

let english = ("English", "english", 1.5)

let all ~folder =
  List.map (made folder)
    [ english; ("Jumbo", "jumbo", 1.5); ("Pixel", "pixel", 60. /. 42.) ]

let named ~folder name =
  Option.value ~default:(made folder english)
    (List.find_opt (fun d -> String.equal d.name name) (all ~folder))

let face deck (card : Game.Card.t) =
  Filename.concat deck.folder (Game.Card.to_string card ^ ".png")

(* scripts/fans.sh's: the fan's first ace to its fourth, each where it lies in
   the fan. *)
let ace_in_fan deck n =
  Filename.concat deck.folder (Printf.sprintf "fan-%d.png" n)
