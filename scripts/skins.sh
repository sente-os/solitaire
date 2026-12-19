#!/bin/sh
# The skins, skins/<skin>/table.jpg, preview.jpg and back.png: each table a texture of
# Poly Haven's, CC0, at 1600 pixels, and each back art/back.svg in the skin's
# colours, drawn by the Mac's Chrome as large as Fomin's faces. Baize is Poly
# Haven's polar fleece dyed green. The preview is the table's corner, as much of
# it as a picture in Looks shows: 9 by 6 of the table's 36 ems. Plain has none of
# them: it is the system's.
set -eu
cd "$(dirname "$0")/.."
chrome="/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
shot() { # <width,height> <png> <url>
  "$chrome" --headless --disable-gpu --hide-scrollbars --user-data-dir="$work/profile" \
    --allow-file-access-from-files --default-background-color=00000000 \
    --window-size="$1" --screenshot="$2" "$3" > /dev/null 2>&1
}
texture() { # <Poly Haven's name> <jpg>
  url=$(curl -fsS -A "solitaire-skins/1.0" "https://api.polyhaven.com/files/$1" \
    | python3 -I -c "import json,sys; print(json.load(sys.stdin)['Diffuse']['2k']['jpg']['url'])")
  curl -fsS -A "solitaire-skins/1.0" -o "$2" "$url"
}
preview() { # <skin's folder>
  set -- "$1" $(sips -g pixelWidth -g pixelHeight "$1/table.jpg" | awk '/pixel/ { print $2 }')
  # From 1, as sips takes an offset of 0 for the middle.
  sips -c $(($3 / 6)) $(($2 / 4)) --cropOffset 1 1 -s formatOptions 85 \
    "$1/table.jpg" --out "$1/preview.jpg" > /dev/null
}
# <skin> <Poly Haven's texture> <back's field> <back's lines>
while read -r skin texture field lines; do
  [ -n "$skin" ] || continue
  mkdir -p "skins/$skin"
  texture "$texture" "$work/$skin.jpg"
  if [ "$skin" = baize ]; then
    # Tiled over a taller page and cut from its middle, which still meets
    # itself: Chrome leaves the last rows of its window white.
    printf '<body style="margin:0"><div style="height:2200px;background:url(%s);filter:grayscale(1) sepia(1) hue-rotate(88deg) saturate(3) contrast(.75) brightness(.45)">' \
      "$work/$skin.jpg" > "$work/dye.html"
    shot 2048,2200 "$work/$skin.png" "file://$work/dye.html"
    sips -c 2048 2048 "$work/$skin.png" > /dev/null
    sips -s format jpeg "$work/$skin.png" --out "$work/$skin.jpg" > /dev/null
  fi
  sips -Z 1600 -s format jpeg -s formatOptions 75 "$work/$skin.jpg" --out "skins/$skin/table.jpg" > /dev/null
  preview "skins/$skin"
  shot 360,540 "$work/back.png" "file://$PWD/art/back.svg?field=$field&lines=$lines"
  sips -z 495 330 "$work/back.png" --out "skins/$skin/back.png" > /dev/null
  echo "skins/$skin"
done <<SKINS
baize polar_fleece 8b1e2d b3485a
oak oak_veneer_01 1f3a68 3f5f95
mahogany dark_wood e9dfc6 c7b48a
rosewood rosewood_veneer1 1e4d2b 3f7a50
velvet velour_velvet 1b2a4a 3d5180
linen rough_linen 2b4c7e 5677b0
leather brown_leather b8902f d9b75c
herringbone poly_wool_herringbone 2a5d9f 5283c4
SKINS
