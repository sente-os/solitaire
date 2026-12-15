#!/bin/bash
NAME=solitaire VERSION=0.1.0 REVISION=1
SUMMARY="Solitaire, Klondike with a choice of cards and tables"
DESCRIPTION="Klondike, with numbered deals and unlimited undo. A game of \
Games', which starts it."
CATEGORIES="games"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run on Haiku from sente-os/packages, which has lib.sh: this folder is its
# packages/solitaire, and this repository its src/solitaire.
ocaml_libraries
opam exec -- dune build --profile release bin/solitaire.exe > "$WORK/build.log" 2>&1
# Where Games looks for its native games: Solitaire is in no menu of its own.
GAME=$STAGE$PREFIX/data/Games/games/solitaire
APP=$GAME/Solitaire
mkdir -p "$GAME"
cp _build/default/bin/solitaire.exe "$APP"
chmod 755 "$APP"
cp -R decks skins sounds "$GAME/"
rc -o "$WORK/Solitaire.rsrc" "$REPO/packages/solitaire/Solitaire.rdef"
xres -o "$APP" "$WORK/Solitaire.rsrc"
mimeset -f "$APP"
create_package
