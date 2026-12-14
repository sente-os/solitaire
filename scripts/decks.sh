#!/bin/sh
# The decks besides the English one (scripts/cards.sh), each card a face
# decks/<deck>/<card>.png 495 pixels high, as the English deck's, and as wide
# as its cards are, from OpenGameArt, CC0:
#   four-colours  Heratexx's classic four-colour deck, in SVG
#   jumbo         Snabisch's jumbo-index deck, its rank and suit side by
#                 side, in SVG framed wrong, so scripts/frame.html frames it
#   pixel         Kenney's playing cards, 42 by 60 pixels, made 8 times as
#                 large with each pixel kept square
# The SVGs are drawn by the Mac's Chrome, the pixels by ffmpeg.
set -eu
cd "$(dirname "$0")/.."
chrome="/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
fetch() { # <file under OpenGameArt's files> <folder>
  curl -fsSL -A "solitaire-decks/1.0" -o "$work/pack.zip" \
    "https://opengameart.org/sites/default/files/$1"
  mkdir -p "$work/$2"
  unzip -q -o "$work/pack.zip" -d "$work/$2"
}
shot() { # <width> <svg> <png>
  "$chrome" --headless --disable-gpu --hide-scrollbars \
    --user-data-dir="$work/profile" --allow-file-access-from-files \
    --default-background-color=00000000 --virtual-time-budget=5000 \
    --window-size="$1,495" --screenshot="$3" \
    "file://$PWD/scripts/frame.html?src=$2&width=$1&height=495" > /dev/null 2>&1
}
ranks="A 2 3 4 5 6 7 8 9 T J Q K"
suits="C D H S"

fetch 4color_deck_by_heratexx.zip four
mkdir -p decks/four-colours
for r in $ranks; do
  for s in $suits; do
    lower=$(printf %s "$s" | tr A-Z a-z)
    shot 356 "$work/four/$r$lower.svg" "decks/four-colours/$r$s.png"
  done
done

fetch Decks.zip jumbo
mkdir -p decks/jumbo
for r in $ranks; do
  for s in $suits; do
    case $s in C) suit=club ;; D) suit=diamond ;; H) suit=heart ;; S) suit=spade ;; esac
    case $r in
      A) rank=Ace ;; T) rank=10 ;; J) rank=Jack ;; Q) rank=Queen ;; K) rank=King ;;
      *) rank=$r ;;
    esac
    shot 330 "$work/jumbo/Decks/Horizontal2/svgs/$suit$rank.svg" "decks/jumbo/$r$s.png"
  done
done

fetch playing-cards-pack_0.zip pixel
mkdir -p decks/pixel
for r in $ranks; do
  for s in $suits; do
    case $s in C) suit=clubs ;; D) suit=diamonds ;; H) suit=hearts ;; S) suit=spades ;; esac
    case $r in [2-9]) rank=0$r ;; T) rank=10 ;; *) rank=$r ;; esac
    ffmpeg -v error -y -i "$work/pixel/PNG/Cards (large)/card_${suit}_$rank.png" \
      -vf "crop=42:60:11:2,scale=336:480:flags=neighbor,format=rgba" \
      "decks/pixel/$r$s.png"
  done
done
ls decks
