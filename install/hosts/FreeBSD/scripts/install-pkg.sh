#!/bin/sh
# FreeBSD
# Install packages from a pkglist

set -e
[ "$#" -eq 1 ] || { echo "Usage: $0 <package-list>" >&2; exit 1; }

set -f
while IFS= read -r package || [ -n "$package" ]; do
    if ! pkg query '%n' "$package" >/dev/null 2>&1; then
        sudo pkg install -y "$package"
    else
        echo "$package is already installed, skipping"
    fi
done < "$1"
sudo -k
