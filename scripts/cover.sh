#!/bin/sh
# The pictures of its page in Games, drawn by the Mac's Chrome from art/ into
# its folder of sente-os/packages' registry, given, where the store has them:
#   cover.jpg       a court card with the title across its waist. Its king,
#                   art/king-of-spades.svg, is the English deck's, CC0, from
#                   Wikimedia Commons: "English pattern king of spades.svg"
#   background.jpg  a deal on the baize, behind the page's head
#   logo.png        the title in the cover's letters, over it
set -eu
[ $# -eq 1 ] || { echo "usage: $0 <packages>/registry/solitaire" >&2; exit 2; }
out=$(cd "$1" && pwd)
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

draw() { # <name> <width> <height>
  "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" --headless \
    --disable-gpu --hide-scrollbars --user-data-dir="$work/profile" \
    --allow-file-access-from-files --default-background-color=00000000 \
    --window-size="$2,$3" --screenshot="$work/$1.png" \
    "file://$PWD/art/$1.html" > /dev/null 2>&1
}

jpeg() { # <name>
  sips -s format jpeg -s formatOptions 85 "$work/$1.png" --out "$out/$1.jpg" > /dev/null
}

draw cover 850 1200
jpeg cover
draw background 1920 620
jpeg background
draw logo 800 168
mv "$work/logo.png" "$out/logo.png"
