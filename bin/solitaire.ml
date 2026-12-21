(* The program: Solitaire, on this computer. *)

open Guitype

let signature = "application/x-vnd.sente-solitaire"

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

let sound name ~file =
  let event = Sound.event name ~file in
  fun () -> Sound.play event

let () =
  let decks = folder "decks"
  and skins = folder "skins"
  and sounds = folder "sounds" in
  Log.setup ();
  Eio_main.run @@ fun env ->
  App.main ~id:signature
    ~about:
      {
        name = "Solitaire";
        version = Version.number;
        description =
          "Solitaire games. The cards are Dmitry Fomin's English pattern, \
           Snabisch's jumbo-index deck and Kenney's pixel deck; the tables are \
           Poly Haven's textures and the sounds Kenney's; all CC0.";
        maker = "Sente";
        since = 2026;
      } (fun () ->
      let random = Random.State.make_self_init () in
      Solitaire_screens.Main_window.make
        {
          clock = env#mono_clock;
          random = Random.State.int random;
          sound;
          warn = prerr_endline;
          decks;
          skins;
          sounds;
        })
