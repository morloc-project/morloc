#!/bin/sh
printf '%s\n' "$*" | sed -e 's|--root [^ ]*|--root <dir>|' -e 's|--source [^ ]*|--source <src>|' \
  -e 's|--out [^ ]*|--out <out>|' -e 's|--snapshot-out [^ ]*|--snapshot-out <snap>|' \
  -e 's|--snapshot [^ ]*|--snapshot <snap>|' -e 's|--lock-fd [0-9]*|--lock-fd <fd>|' \
  -e 's|--registration [^ ]*|--registration <reg>|' -e 's|--proof [^ ]*|--proof <proof>|' \
  -e 's|--proof-bytes [^ ]*|--proof-bytes <bytes>|' -e 's|--spec /[^ ]*|--spec <spec>|' \
  -e 's|--lang-support [^ ]*|--lang-support <ls>|' >> "$HOOK_LOG"
if [ "$1" = hook ] && [ -n "$HOOK_LEGACY" ]; then
  echo "error: unrecognized subcommand 'hook'" >&2
  exit 2
fi
[ "$1" = hook ] || exit 0
verb=$2
prev=
for a in "$@"; do
  if [ "$prev" = --lang-support ]; then grep -q '"languages"' "$a" || { echo "no language support in $a" >&2; exit 7; }; fi
  prev=$a
done
if [ "$verb" = "$HOOK_FAIL" ]; then echo "refused by the fake hook" >&2; exit 1; fi
case "$verb" in
  check) echo build ;;
  prepare)
    while [ $# -gt 0 ]; do
      if [ "$1" = --name ]; then name=$2; fi
      if [ "$1" = --out ]; then printf '{"name":"%s"}\n' "$name" > "$2"; fi
      if [ "$1" = --spec ]; then tr -d ' \n' < "$2" | grep -o '"languages":\[[^]]*\]' >> "$HOOK_LOG"; fi
      shift
    done ;;
  lock-file) echo "$HOOK_LOCK" ;;
esac
exit 0
