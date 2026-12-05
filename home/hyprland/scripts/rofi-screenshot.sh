#!/bin/sh
# rofi's own screenshot (Alt+S or Print while rofi is open), handled like
# Print elsewhere: into ~/Pictures/Screenshots and onto the clipboard.
# rofi passes the file it wrote to ~/Pictures as $1 (on-screenshot-taken).
src=$1
[ -f "$src" ] || exit 1
dir=$HOME/Pictures/Screenshots
mkdir -p "$dir"
dst=$dir/$(date +%Y%m%d_%H%M%S)-rofi.png
mv "$src" "$dst" || exit 1
wl-copy --type image/png <"$dst"
notify-send -i "$dst" "Screenshot of rofi" "$(basename "$dst"), copied" 2>/dev/null || true
