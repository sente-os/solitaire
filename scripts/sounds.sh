#!/bin/sh
# The sounds, sounds/*.ogg: Kenney's Casino Audio, CC0, from OpenGameArt,
# each renamed for the event it plays at, its silence cut from both ends so
# that it sounds as the card moves, and cut to [seconds] if given, fading
# out. Needs ffmpeg.
set -eu
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
curl -fsSL -A "solitaire-sounds/1.0" -o "$work/pack.zip" \
  https://opengameart.org/sites/default/files/kenney_casino-audio.zip
unzip -q "$work/pack.zip" -d "$work/pack"
mkdir -p sounds
# Its start is cut where the card is heard, its end only where it has died
# away.
start="silenceremove=start_periods=1:start_threshold=-40dB:start_silence=0.005"
end="silenceremove=start_periods=1:start_threshold=-50dB:start_silence=0.02"
while read -r theirs ours seconds; do
  cut=""
  if [ -n "$seconds" ]; then
    cut=",atrim=0:$seconds,afade=t=out:st=$(echo "$seconds - 0.4" | bc):d=0.4"
  fi
  ffmpeg -v error -y -i "$work/pack/Audio/$theirs.ogg" \
    -af "$start,areverse,$end,afade=t=in:d=0.02,areverse$cut" \
    -c:a libvorbis -q:a 5 "sounds/$ours.ogg"
done <<SOUNDS
card-place-1 placed
card-slide-1 drawn
card-shuffle dealt 2.2
card-place-3 up
card-fan-1 won
SOUNDS
ls sounds
