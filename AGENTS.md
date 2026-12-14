# AGENTS.md

Solitaire is in OCaml: a program for Haiku and air/OS on guitype, whose games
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
test/   tests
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
