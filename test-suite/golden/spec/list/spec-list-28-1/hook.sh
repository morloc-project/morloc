#!/bin/sh
[ "$1" = hook ] || exit 0
if [ "$2" = registered ]; then
  printf '[{"registration":1,"name":"zeta","source":"/nonexistent/zeta.loc","reason":"register","spec":{}},'
  printf '{"registration":1,"name":"alpha","source":"%s/alpha.loc","reason":"register","spec":{}}]\n' "$HOOK_DIR"
fi
exit 0
