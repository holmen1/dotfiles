#!/bin/sh
# Artix Linux — install packages from a pkglist or standard input.

set -e

if [ "$#" -gt 0 ]; then
    [ -f "$1" ] || { echo "Error: $1 not found" >&2; exit 1; }
    exec < "$1"
fi

sudo pacman -S --needed - < "$1"
sudo -k
