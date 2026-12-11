#!/bin/sh
# OpenBSD

set -e

[ "$#" -eq 1 ] || {
    echo "Usage: $0 <package-list>" >&2
    exit 1
}
[ -r "$1" ] || {
    echo "Error: cannot read package list: $1" >&2
    exit 1
}

doas pkg_add -l "$1"

