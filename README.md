# Solitaire

**A solitaire collection for [Haiku](https://www.haiku-os.org).**

Solitaire plays Klondike, Spider, FreeCell, Pyramid and TriPeaks, with a choice
of cards and tables.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/solitaire/ci.yml?branch=main&label=ci)](https://github.com/sente-os/solitaire/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/solitaire?label=release)](https://github.com/sente-os/solitaire/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/games/screenshot-4.png" width="820" alt="A game of Klondike in Solitaire"></p>

## Features

- **Klondike**: the stock turns one card or three.
- **Spider**: two packs, in one suit, two or four.
- **FreeCell**: four free cells, and the deals every FreeCell numbers alike.
- **Pyramid**: cards taken off in pairs that make thirteen.
- **TriPeaks**: three peaks, taken off a card up or down at a time.
- **Numbered deals**: the same number is always the same deal.
- **Undo**: every move can be taken back.
- **Help with the dull part**: a double-click sends a card where it goes, and cards no longer needed go up by themselves.
- **Looks**: decks and tables to choose from.
- **Motion and sound**: cards glide where they go, and a won game's bounce away across the table.

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install solitaire
```

On [air/OS](https://airos.works), 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install solitaire
```

Solitaire is played from [Games](https://github.com/sente-os/games), on the
shelf with the rest: install that as well.

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

The cards are Dmitry Fomin's English pattern, Snabisch's jumbo-index deck and
Kenney's pixel deck; the tables are Poly Haven's textures and the sounds
Kenney's; all CC0.

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
