#!/bin/sh
# Each deck's four aces in a fan, as a won game shows them: an ace to a
# picture, decks/<deck>/fan-1.png to fan-4.png, all of one size, so that laid
# over each other they are the fan. Drawn by the Mac's Chrome from the deck's
# own faces, scripts/cards.sh's and scripts/decks.sh's.
set -eu
cd "$(dirname "$0")/.."
chrome="/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
for deck in decks/*/; do
  deck=${deck%/}
  while read -r n ace angle; do
    cat > "$work/ace.html" <<HTML
<body style="margin:0;background:transparent">
<img src="file://$PWD/$deck/$ace.png" style="position:absolute;left:265px;
top:45px;height:330px;transform-origin:50% 150%;transform:rotate(${angle}deg);
filter:drop-shadow(-3px 4px 5px rgba(0,0,0,.45))">
HTML
    "$chrome" --headless --disable-gpu --hide-scrollbars \
      --user-data-dir="$work/profile" --allow-file-access-from-files \
      --default-background-color=00000000 --window-size=760,440 \
      --screenshot="$deck/fan-$n.png" "file://$work/ace.html" > /dev/null 2>&1
  done <<ACES
1 AS -24
2 AH -8
3 AC 8
4 AD 24
ACES
  echo "$deck"
done
