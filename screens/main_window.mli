(** Solitaire's window: the table a game is played on, its menus, and Looks…,
    where the cards and the table are chosen. *)

type computer = {
  clock : Eio.Time.Mono.ty Eio.Resource.t;
      (** What cards move by, and a game is timed by. *)
  random : int -> int;
      (** One of so many numbers, from 0: which deal a new game is. *)
  sound : string -> file:string -> unit -> unit;
      (** Lists a sound event of that name, as {!Guitype.Sound.event} does, and
          gives what plays it. Asked once for each, as the window is made. *)
  warn : string -> unit;  (** Hears why a choice could not be kept. *)
  decks : string;  (** Where each deck has its folder, with a picture a card. *)
  skins : string;  (** Where each skin has its folder. *)
  sounds : string;  (** The folder of the sounds' files. *)
}
(** The computer it runs on, as the window needs it. *)

val make : computer -> unit
(** Opens the window, inside {!Guitype.App.run}, and deals the game last chosen,
    once the pictures of the look last chosen are read. *)
