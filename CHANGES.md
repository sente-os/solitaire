# Changes

## 0.2.4 (2026-12-24)

Solitaire quits safely while its cards are still being read.

### Changed

- Its description in Bento and HaikuDepot is the one in its README.

### Fixed

- Solitaire can be quit as it opens, while the pictures of its cards are still
  being read. It could crash.

## 0.2.3 (2026-12-22)

Solitaire plays from Games with no repository.

### New

- Solitaire plays from Games with no repository enabled: what starts it comes
  with its package.

### Changed

- The package names its repository on GitHub as its homepage first, which
  HaikuDepot links to, and getsente.io second.

## 0.2.2 (2026-12-21)

About names the version that is installed.

### Fixed

- About shows the version that is installed: it showed the one before.

## 0.2.1 (2026-12-21)

A game opens without a flash of its cards or of a won game.

### Fixed

- Pyramid and TriPeaks no longer flash "You won!" as they open.
- A game no longer flashes all its cards, laid out, before it deals them.
- Text stands in the middle of its buttons and fields, whatever its font.

## 0.2.0 (2026-12-19)

FreeCell, Spider, Pyramid and TriPeaks join Klondike.

### New

- FreeCell, chosen in the Game menu, which keeps the choice: every card face up,
  four free cells, and the same numbered deals as every other FreeCell.
- Spider, in one, two or four suits; Pyramid; and TriPeaks.
- An empty foundation shows the ace it begins with.
- Cards dragged go to the nearest pile that takes them.

### Changed

- Cards no longer turn over as they glide: each shows its new face at once.
- The window can be made as large as the screen, and its cards grow with it.

### Fixed

- Its page in Games shows screenshots: the table, its looks, and two others.
- Its page has a picture and a logo at its head, as every other game's has.
- Looks shows its tables at once: it read each one's whole texture to show a
  corner of it.
- A game opens with its cards and table drawn: on a busy computer it was dealt
  before their pictures were read. Other looks are worn once theirs are.
- A won game's four aces are laid at once, not seconds apart.
- Undoing while a card is dragged lets go of it.
- Quick clicks on the stock each draw: every second one was lost.
- Spider says once, not twice, why it deals no row onto an empty column.

## 0.1.0 (2026-12-16)

First public release.

### New

- Klondike, the stock turning one card or three, with numbered deals: the same
  number is always the same deal.
- Every move can be taken back; a double-click sends a card where it goes, and
  cards no longer needed go up by themselves.
- Looks: decks and tables to choose from.
- Cards glide and turn, with sounds, and a won game's bounce away across the
  table.
- It is played from Games, which lists it.
