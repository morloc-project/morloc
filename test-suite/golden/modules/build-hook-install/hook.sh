#!/bin/sh
printf '%s\n' "$*" | sed -e 's|--root [^ ]*|--root <dir>|' -e 's|--source [^ ]*|--source <src>|' \
  -e 's|--out [^ ]*|--out <out>|' -e 's|--snapshot-out [^ ]*|--snapshot-out <snap>|' \
  -e 's|--snapshot [^ ]*|--snapshot <snap>|' -e 's|--lock-fd [0-9]*|--lock-fd <fd>|' \
  -e 's|--registration [^ ]*|--registration <reg>|' -e 's|--proof [^ ]*|--proof <proof>|' >> "$HOOK_LOG"
if [ "$1" = hook ] && [ -n "$HOOK_LEGACY" ]; then
  echo "error: unrecognized subcommand 'hook'" >&2
  exit 2
fi
[ "$1" = hook ] || exit 0
verb=$2
case "$verb" in
  check) echo build ;;
  prepare)
    while [ $# -gt 0 ]; do
      if [ "$1" = --out ]; then echo '{}' > "$2"; fi
      shift
    done
    echo "$HOOK_LOCK" ;;
esac
exit 0
