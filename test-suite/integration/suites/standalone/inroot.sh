#!/bin/sh
# inroot.sh ROOT COMMAND...: run a command with ROOT as the whole file
# system. ROOT holds /proc and what the caller put there, as a container
# image made from nothing does.
root="$1"
shift
# shellcheck disable=SC2016
exec unshare -rm sh -c 'mount --rbind /proc "$0/proc" && exec chroot "$0" "$@"' "$root" "$@"
