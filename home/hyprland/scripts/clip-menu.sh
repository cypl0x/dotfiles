#!/usr/bin/env bash
# Clipboard history for rofi (SUPER+Y): cliphist's entries, images as previews.
#
# A rofi script mode, like cliphist's own cliphist-rofi-img, with what that
# one got wrong here:
# - each entry showed cliphist's number first ("35647  some text"); the
#   number now travels as the row's info (ROFI_INFO), out of sight
# - each row was as tall as a 96 px preview, text ones too, so ten rows were
#   taller than the screen and the search field was cut off at the top;
#   the sizes are in the launch command now (clipMenu in hyprland.lua)
#
# Run by rofi: with no argument it lists; after a pick, rofi runs it again
# with the row's text and ROFI_INFO set, and the entry goes to the clipboard.
set -euo pipefail

if [ "${ROFI_RETV:-0}" = 1 ] && [ -n "${ROFI_INFO:-}" ]; then
  printf '%s\t' "$ROFI_INFO" | cliphist decode | wl-copy
  exit 0
fi

tmp="${XDG_RUNTIME_DIR:-/tmp}/clip-menu"
rm -rf "$tmp"
mkdir -p "$tmp"
chmod 700 "$tmp"

printf '\0no-custom\x1ftrue\n'
cliphist list | while IFS=$'\t' read -r id text; do
  case "$text" in
  '<meta http-equiv='*) continue ;; # browsers' HTML copies: noise
  *'binary data'*)
    # "[[ binary data 23 KiB png 64x64 ]]"
    [[ $text =~ binary\ data\ ([^ ]+\ [^ ]+)\ (png|jpe?g|bmp)\ ([0-9x]+) ]] || continue
    ext=${BASH_REMATCH[2]}
    printf '%s\t' "$id" | cliphist decode >"$tmp/$id.$ext" 2>/dev/null || continue
    printf '%s\0icon\x1f%s\x1finfo\x1f%s\n' "image ${BASH_REMATCH[3]} · ${BASH_REMATCH[1]}" "$tmp/$id.$ext" "$id"
    ;;
  *) printf '%s\0info\x1f%s\n' "$text" "$id" ;;
  esac
done
