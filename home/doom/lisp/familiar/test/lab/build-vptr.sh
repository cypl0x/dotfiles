#!/bin/sh
# build-vptr.sh DIR: compile vptr (a virtual pointer for wlroots compositors)
# into DIR.  Needs a C compiler, wayland-scanner, libwayland-client with its
# headers, and the protocol wlr-virtual-pointer-unstable-v1.xml; each is
# taken from the environment if set, else looked for in the Nix store.
set -eu
out=${1:?directory}
here=$(cd "$(dirname "$0")" && pwd)

pick() { # the last existing path of a glob pattern
  last=
  # shellcheck disable=SC2086  # the pattern is meant to expand
  for path in $1; do [ -e "$path" ] && last=$path; done
  echo "$last"
}
scanner=${WAYLAND_SCANNER:-$(command -v wayland-scanner 2>/dev/null ||
  pick '/nix/store/*-wayland-scanner-*-bin/bin/wayland-scanner')}
xml=${VIRTUAL_POINTER_XML:-$(pick '/nix/store/*/wlr-protocols/unstable/wlr-virtual-pointer-unstable-v1.xml')}
[ -n "$xml" ] || xml=$(pick '/nix/store/*/share/wlr-protocols/unstable/wlr-virtual-pointer-unstable-v1.xml')
# By the header: the pattern alone finds egl-wayland too, which has none.
inc=${WAYLAND_INCLUDE:-$(dirname "$(pick '/nix/store/*-wayland-[0-9]*-dev/include/wayland-client.h')")}
[ -n "$scanner" ] && [ -n "$xml" ] && [ -f "$inc/wayland-client.h" ] ||
  {
    echo "build-vptr: wayland-scanner, the protocol XML or the headers were not found" >&2
    exit 1
  }

"$scanner" client-header "$xml" "$out/vp.h"
"$scanner" private-code "$xml" "$out/vp.c"
# The library for this machine's word size: the first that links.
for lib in ${WAYLAND_LIB:-/nix/store/*-wayland-[0-9]*/lib} /usr/lib /usr/lib64; do
  [ -e "$lib/libwayland-client.so" ] || continue
  if ${CC:-cc} -O1 -o "$out/vptr" "$here/vptr.c" "$out/vp.c" -I"$inc" -I"$out" \
    -L"$lib" -lwayland-client -Wl,-rpath,"$lib" 2>/dev/null; then
    exit 0
  fi
done
echo "build-vptr: no libwayland-client that links" >&2
exit 1
