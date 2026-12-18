#!/bin/sh
# Depuis la racine du dépôt, après dune build. Aucun accès à la webcam.
set -eu
bin=${BGCAM_BIN:-_build/default/src/main.exe}
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export XDG_RUNTIME_DIR="$tmp"
for avatar in skeleton santa; do
  printf '[background]\navatar = "%s"\n[gestures]\nenabled = false\n' "$avatar" >"$tmp/config.toml"
  for color in magenta lime; do
    ffmpeg -y -loglevel error -f lavfi -i "color=$color:s=1280x720" -frames:v 1 "$tmp/$color.jpg"
    for mode in none blur examples/plage; do
      "$bin" --config "$tmp/config.toml" --input "$tmp/$color.jpg" --bg "$mode" \
        --frames 3 --no-output --snapshot "$tmp/$color-${mode##*/}.jpg"
    done
    cmp "$tmp/$color-none.jpg" "$tmp/$color-blur.jpg"
  done
  for mode in none blur plage; do
    cmp "$tmp/lime-$mode.jpg" "$tmp/magenta-$mode.jpg"
  done
  if cmp -s "$tmp/lime-none.jpg" "$tmp/lime-plage.jpg"; then
    echo "Le fond de plage ne s'affiche pas" >&2
    exit 1
  fi
done
echo "OK : les deux entrées donnent la même sortie pour chaque fond."
