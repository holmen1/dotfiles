#!/bin/sh
# OpenBSD

set -e

if [ "$#" -gt 0 ]; then
    [ -f "$1" ] || { echo "Error: $1 not found" >&2; exit 1; }
    exec < "$1"
fi
doas pkg_add -l "$1"

