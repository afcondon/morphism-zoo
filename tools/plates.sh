#!/bin/sh
# Web-sized copies of the plates, at most 900px on a side. The scans in
# public/plates/ (Tenniel) and public/plates/audubon/ stay as they came.
# Tenniel's are shrunk whole; Audubon's are cropped first, to the birds,
# by the fractions in tools/audubon-crops.tsv.
set -eu
plates=public/plates
scratch=${TMPDIR:-/tmp}/zoo-plates
mkdir -p "$plates/web" "$plates/audubon/web" "$scratch"

for scan in "$plates"/*.jpg; do
  sips -Z 900 -s formatOptions 72 "$scan" --out "$plates/web/" > /dev/null
done

grep -v '^#' tools/audubon-crops.tsv | while IFS="$(printf '\t')" read -r file left top width height; do
  scan="$plates/audubon/$file.jpg"
  pixels() { sips -g "$1" "$scan" | awk '/pixel/ { print $2 }'; }
  across=$(pixels pixelWidth)
  down=$(pixels pixelHeight)
  cropWidth=$(awk "BEGIN { printf \"%d\", $across * $width }")
  cropHeight=$(awk "BEGIN { printf \"%d\", $down * $height }")
  offsetX=$(awk "BEGIN { printf \"%d\", $across * $left }")
  offsetY=$(awk "BEGIN { printf \"%d\", $down * $top }")
  sips -c "$cropHeight" "$cropWidth" --cropOffset "$offsetY" "$offsetX" "$scan" --out "$scratch/$file.jpg" > /dev/null
  sips -Z 900 -s formatOptions 72 "$scratch/$file.jpg" --out "$plates/audubon/web/$file.jpg" > /dev/null
done
