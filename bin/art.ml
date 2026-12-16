(* What a table and its cards are drawn with: the decks, the skins, and
   the shapes drawn where there is no picture. *)

open Guitype
module Card = Game.Card
module Table = Game.Table

(* The decks, skins and sounds are beside the program in its package, and at the
   repository's root beside _build/default/bin/solitaire.exe in a build. *)
let folder name =
  let program =
    if Filename.is_relative Sys.executable_name then
      Filename.concat (Sys.getcwd ()) Sys.executable_name
    else Sys.executable_name
  in
  let here = Filename.dirname program in
  let beside = Filename.concat here name in
  if Sys.file_exists beside then beside
  else
    Filename.concat
      (Filename.dirname (Filename.dirname (Filename.dirname here)))
      name

let decks = folder "decks"
let skins = folder "skins"
let sounds = folder "sounds"

let rect (r : Layout.rect) : Drawing.rect =
  { left = r.left; top = r.top; right = r.right; bottom = r.bottom }

let inset (r : Drawing.rect) by : Drawing.rect =
  {
    left = r.left +. by;
    top = r.top +. by;
    right = r.right -. by;
    bottom = r.bottom -. by;
  }

let rank_text (card : Card.t) =
  match card.rank with
  | Ace -> "A"
  | Jack -> "J"
  | Queen -> "Q"
  | King -> "K"
  | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten ->
      Int.to_string (Card.rank_to_int card.rank)

let suit_text (card : Card.t) =
  match card.suit with
  | Clubs -> "\u{2663}"
  | Diamonds -> "\u{2666}"
  | Hearts -> "\u{2665}"
  | Spades -> "\u{2660}"

(* A card's corners are as round as Fomin's. *)
let radius (frame : Drawing.rect) =
  Float.round ((frame.right -. frame.left) *. 0.05)

let edge frame =
  (* A line one pixel wide is sharp only on a pixel's middle. *)
  Drawing.stroke
    (Faded (Panel_text, 0.45))
    ~width:1.
    (Drawing.rounded ~radius:(radius frame) (inset frame 0.5))

(* The whole picture in the frame: squeezed, as a card is when it turns,
   rather than cut. *)
let whole (picture : Drawing.picture) frame =
  Drawing.Shape
    (Image
       ( picture,
         { left = 0.; top = 0.; right = picture.width; bottom = picture.height },
         frame ))

(* A picture for a frame so high, read twice as high: guitype reads one at its
   height in points, and a screen at 200% has two pixels to each. *)
let sharp ~(size : Drawing.size) ~height file =
  size.read ~height:(height *. 2.) file

let card ~(size : Drawing.size) ~(skin : Skin.t) ~(deck : Deck.t)
    (placed : Table.placed) (frame : Drawing.rect) : _ Drawing.t list =
  let height = frame.bottom -. frame.top in
  let shape = Drawing.rounded ~radius:(radius frame) frame in
  let picture file = Option.bind file (sharp ~size ~height) in
  match placed.face with
  | Down -> (
      match picture skin.back with
      | Some back -> [ whole back frame ]
      | None ->
          [
            Drawing.fill Highlight shape;
            Drawing.stroke
              (Faded (Document, 0.5))
              ~width:1.
              (Drawing.rounded
                 ~radius:(radius frame /. 2.)
                 (inset frame (Float.round (size.em *. 0.3) +. 0.5)));
            edge frame;
          ])
  | Up -> (
      match picture (Some (Deck.face deck placed.card)) with
      | Some face -> [ whole face frame ]
      | None ->
          let colour : Drawing.color =
            match Card.colour placed.card with
            | Red -> Rgb (Color.rgb ~red:200 ~green:30 ~blue:40)
            | Black -> Document_text
          in
          [
            Drawing.fill Document shape;
            Drawing.text colour ~size:size.em ~bold:true
              { x = frame.left +. (size.em *. 0.4); y = frame.top +. size.em }
              (rank_text placed.card ^ suit_text placed.card);
            edge frame;
          ])

(* Has every picture of a card so high read, and kept for as long as it is asked
   at each drawing: one read only as its card turns over would come a frame or
   two late. *)
let keep_cards ~(size : Drawing.size) ~(skin : Skin.t) ~(deck : Deck.t) ~height
    =
  let keep file = ignore (sharp ~size ~height file : Drawing.picture option) in
  Option.iter keep skin.back;
  List.iter (fun card -> keep (Deck.face deck card)) Card.deck

(* The skin's cover, its seamless texture laid in squares so many ems a side
   from the frame's corner, cut at its edges; the panel's colour for Plain,
   and while it is read. [within] covers that part of it alone. *)
let tile = 36.

let table ~(size : Drawing.size) ~(skin : Skin.t) ?within (frame : Drawing.rect)
    : _ Drawing.t list =
  let shown : Drawing.rect = Option.value within ~default:frame in
  let side = Float.round (size.em *. tile) in
  let plain = [ Drawing.fill Panel (Drawing.rounded ~radius:0. shown) ] in
  match Option.bind skin.table (sharp ~size ~height:side) with
  | None -> plain
  | Some cover ->
      let across =
        Float.to_int (Float.ceil ((frame.right -. frame.left) /. side))
      and down =
        Float.to_int (Float.ceil ((frame.bottom -. frame.top) /. side))
      in
      List.concat_map
        (fun row ->
          List.filter_map
            (fun column ->
              let left = frame.left +. (Float.of_int column *. side)
              and top = frame.top +. (Float.of_int row *. side) in
              let from_left = Float.max shown.left left
              and from_top = Float.max shown.top top
              and right = Float.min shown.right (left +. side)
              and bottom = Float.min shown.bottom (top +. side) in
              (* A square cut by the frame shows its own corner, not its
                 middle, so it meets the next. *)
              let part : Drawing.rect =
                {
                  left = cover.width *. (from_left -. left) /. side;
                  top = cover.height *. (from_top -. top) /. side;
                  right = cover.width *. (right -. left) /. side;
                  bottom = cover.height *. (bottom -. top) /. side;
                }
              in
              if right > from_left && bottom > from_top then
                Some
                  (Drawing.Shape
                     (Image
                        ( cover,
                          part,
                          { left = from_left; top = from_top; right; bottom } )))
              else None)
            (List.init across Fun.id))
        (List.init down Fun.id)
