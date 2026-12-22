# AGENTS.md

Solitaire is in OCaml: a program for Haiku on guitype, whose games
are played by one engine.

## Commands

```sh
make setup    # once
make test
make lint
```

They run on any system.

## Layout

```
game/   the engine: cards, numbered deals, a game's rules as data, and the
        table they are played on; each game, as Klondike, its rules
layout/ where each pile and card lies on a table of a given size, and what
        is under the pointer
motion/ how cards glide from one layout to the next, and a won
        table fanned out
screens/ its window, the decks and skins it draws, and Looks…, where they are
        chosen; test/test_screens.mlx plays in it with no display
bin/    the program: the window, on this computer
decks/  each deck's faces, CC0: english/ Fomin's, fetched by scripts/cards.sh;
        jumbo/ and pixel/, Snabisch's and Kenney's, made by scripts/decks.sh
skins/  each skin's table and card back, made by scripts/skins.sh from Poly
        Haven's textures, CC0, and art/back.svg
art/    what the scripts draw from
sounds/ Kenney's card sounds, CC0, fetched by scripts/sounds.sh
scripts/ what fetches and makes decks/, skins/, sounds/, on the Mac, and
        the cover, background and logo of its page in Games, which
        sente-os/packages keeps in registry/solitaire/
test/   tests
package/ its Haiku package's recipe, which sente-os/packages builds, and
        run.toml, which it installs, how Games starts it
```

## Rules

- A game is its rules, a `Rules.t`, and nothing else: a game that needs what
  the rules cannot say adds a case to them, which the engine then plays for
  every game.
- A table is a value. A move returns a new one, or the reason it is refused;
  undo is the table before.
- A deal's number shuffles by Microsoft FreeCell's shuffle, so that FreeCell's
  numbers are everyone's, and the same number is the same deal for good.
- KPatience, AisleRiot and PySolFC are read for rules and behaviour and never
  translated: they are GPL, and Solitaire is MIT.
- Solitaire is a native game of Games': it shows nowhere else.
- A sound is a system sound event, "Solitaire: …", so a person changes or
  silences it in Sounds; Game ▸ Sounds silences them all.
- Art is CC0 alone, and credited in About: the faces Fomin's, Snabisch's and
  Kenney's, the tables Poly Haven's, the sounds Kenney's, the backs our own.
  The cover's king is the English deck's.
