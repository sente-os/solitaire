#!/bin/sh
# The sounds, sounds/*.ogg: Kenney's Casino Audio, CC0, from OpenGameArt,
# each renamed for the event it plays at.
set -eu
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
curl -fsSL -A "solitaire-sounds/1.0" -o "$work/pack.zip" \
  https://opengameart.org/sites/default/files/kenney_casino-audio.zip
unzip -q "$work/pack.zip" -d "$work/pack"
mkdir -p sounds
while read -r theirs ours; do
  cp "$work/pack/Audio/$theirs.ogg" "sounds/$ours.ogg"
done <<SOUNDS
card-place-1 placed
card-slide-1 drawn
card-shuffle dealt
card-place-3 up
card-fan-1 won
SOUNDS
ls sounds
