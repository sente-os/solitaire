(* How the table looks: what it is covered with and the cards' backs,
   scripts/skins.sh's, or the system's own colours. *)

type t = {
  name : string;
  table : string option;  (** A picture, square, that covers the table. *)
  back : string option;  (** A picture of a card's back. *)
}

let made folder name =
  let skin = Filename.concat folder (String.lowercase_ascii name) in
  {
    name;
    table = Some (Filename.concat skin "table.jpg");
    back = Some (Filename.concat skin "back.png");
  }

let all ~folder =
  List.map (made folder)
    [
      "Baize";
      "Oak";
      "Mahogany";
      "Rosewood";
      "Velvet";
      "Linen";
      "Leather";
      "Herringbone";
    ]
  @ [ { name = "Plain"; table = None; back = None } ]

let named ~folder name =
  match List.find_opt (fun s -> String.equal s.name name) (all ~folder) with
  | Some skin -> skin
  | None -> made folder "Baize"
