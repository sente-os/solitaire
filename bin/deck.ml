(* The cards' faces: a deck of scripts/cards.sh's or scripts/decks.sh's,
   each in its folder under decks/, a face a card, and how tall its cards are
   to their width. *)

type t = {
  name : string;
  folder : string;
  aspect : float;  (** A card's height to its width. *)
}

let all ~folder =
  List.map
    (fun (name, files, aspect) ->
      { name; folder = Filename.concat folder files; aspect })
    [
      ("English", "english", 1.5);
      ("Four colours", "four-colours", 334. /. 240.);
      ("Jumbo", "jumbo", 1.5);
      ("Pixel", "pixel", 60. /. 42.);
    ]

let named ~folder name =
  let all = all ~folder in
  match List.find_opt (fun d -> String.equal d.name name) all with
  | Some deck -> deck
  | None -> (
      match all with
      | english :: _ -> english
      | [] -> { name; folder; aspect = 1.5 })

let face deck (card : Game.Card.t) =
  Filename.concat deck.folder (Game.Card.to_string card ^ ".png")

(* scripts/fans.sh's: the fan's first ace to its fourth, each where it lies in
   the fan. *)
let ace_in_fan deck n =
  Filename.concat deck.folder (Printf.sprintf "fan-%d.png" n)
