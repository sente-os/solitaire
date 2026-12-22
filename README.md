# Solitaire

**A solitaire collection for [Haiku](https://www.haiku-os.org).**

Solitaire has your favourite card games in one app: Klondike, Spider, FreeCell,
Pyramid and TriPeaks. Play on green baize, oak or velvet, with classic cards or
pixel ones. Take back as many moves as you like, and when you win, the cards
bounce away across the table.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/solitaire/ci.yml?branch=main&label=ci)](https://github.com/sente-os/solitaire/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/solitaire?label=release)](https://github.com/sente-os/solitaire/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/solitaire/screenshot-1.png" width="820" alt="A game of Klondike in Solitaire"></p>

## Features

- **As hard as you like**: turn one card or three in Klondike, and play Spider in one suit, two or four.
- **Easy on the eyes**: choose the Jumbo cards for large numbers, or enlarge the window, and the cards grow with it.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/solitaire/screenshot-2.png" width="820" alt="The tables and cards to choose from in Solitaire"></p>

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

You start Solitaire from [Games](https://github.com/sente-os/games), where it
stands among your other games, so install that as well.

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

The cards are Dmitry Fomin's English pattern, Snabisch's jumbo-index deck and
Kenney's pixel deck; the tables are Poly Haven's textures and the sounds
Kenney's; all CC0.

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
