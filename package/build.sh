#!/bin/bash
NAME=solitaire VERSION=0.2.4 REVISION=1
SUMMARY="A solitaire collection"
DESCRIPTION="Solitaire has your favourite card games in one app: Klondike, \
Spider, FreeCell, Pyramid and TriPeaks. Play on green baize, oak or velvet, \
with classic cards or pixel ones. Take back as many moves as you like, and \
when you win, the cards bounce away across the table."
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://github.com/sente-os/solitaire https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/solitaire, and this repository its src/solitaire.
#
# Where Games looks for its native games: Solitaire is in no menu of its own.
GAME=data/Games/games/solitaire
ocaml_program bin/solitaire.exe $GAME/Solitaire Solitaire.rdef Icon.rdef
cp -R decks skins sounds "$STAGE$PREFIX/$GAME/"
games_run
create_package games
