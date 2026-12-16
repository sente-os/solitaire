#!/bin/sh
# The cover Games shows, page/cover.jpg: art/cover.html, a court card with the
# title across its waist, drawn by the Mac's Chrome. Its king, art/
# king-of-spades.svg, is the upper half of the Atlasnye deck's, which Adolf
# Charlemagne drew in 1862, without its card and with ivory marks. The drawing
# is CC0, from Wikimedia Commons: "Atlas deck king of spades.svg".
set -eu
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
"/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" --headless \
  --disable-gpu --hide-scrollbars --user-data-dir="$work/profile" \
  --allow-file-access-from-files --window-size=850,1200 \
  --screenshot="$work/cover.png" "file://$PWD/art/cover.html" > /dev/null 2>&1
mkdir -p page
sips -s format jpeg -s formatOptions 85 "$work/cover.png" --out page/cover.jpg > /dev/null
