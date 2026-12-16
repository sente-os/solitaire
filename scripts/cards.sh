#!/bin/sh
# The English deck's faces, decks/english/<card>.png, from Dmitry Fomin's English pattern deck
# on Wikimedia Commons, CC0, as Commons draws them, 330 pixels wide: one of the
# widths it keeps drawn, and twice a card's width on a large window at air/OS's
# 200% scale. A card already here is kept.
set -eu
cd "$(dirname "$0")/.."
width=330
mkdir -p decks/english
for suit in clubs diamonds hearts spades; do
  for rank in ace 2 3 4 5 6 7 8 9 10 jack queen king; do
    case $rank in
      ace) r=A ;; 10) r=T ;; jack) r=J ;; queen) r=Q ;; king) r=K ;; *) r=$rank ;;
    esac
    s=$(printf %s "$suit" | cut -c1 | tr a-z A-Z)
    [ -f "decks/english/$r$s.png" ] && continue
    name="English_pattern_${rank}_of_${suit}.svg"
    # Commons keeps a file under the first one and two hex digits of its
    # name's MD5.
    hash=$(printf %s "$name" | md5 -q)
    a=$(printf %s "$hash" | cut -c1)
    ab=$(printf %s "$hash" | cut -c1-2)
    curl -fsSL --retry 3 --retry-delay 30 -A "solitaire-cards/1.0" -o "decks/english/$r$s.png.part" \
      "https://upload.wikimedia.org/wikipedia/commons/thumb/$a/$ab/$name/${width}px-$name.png"
    mv "decks/english/$r$s.png.part" "decks/english/$r$s.png"
    sleep 2 # Commons refuses a quicker run
  done
done
