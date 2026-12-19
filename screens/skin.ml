(* How the table looks: what it is covered with and the cards' backs,
   scripts/skins.sh's, or the system's own colours. *)

type t = {
  name : string;
  table : string option;  (** A picture, square, that covers the table. *)
  preview : string option;
      (** A corner of that picture, small, for Looks to show: to read every
          skin's whole one takes long enough to be seen. *)
  back : string option;  (** A picture of a card's back. *)
}

let made folder name =
  let skin = Filename.concat folder (String.lowercase_ascii name) in
  {
    name;
    table = Some (Filename.concat skin "table.jpg");
    preview = Some (Filename.concat skin "preview.jpg");
    back = Some (Filename.concat skin "back.png");
  }

let baize = "Baize"

let all ~folder =
  List.map (made folder)
    [
      baize;
      "Oak";
      "Mahogany";
      "Rosewood";
      "Velvet";
      "Linen";
      "Leather";
      "Herringbone";
    ]
  @ [ { name = "Plain"; table = None; preview = None; back = None } ]

let named ~folder name =
  Option.value ~default:(made folder baize)
    (List.find_opt (fun s -> String.equal s.name name) (all ~folder))
