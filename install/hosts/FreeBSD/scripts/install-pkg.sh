#!/bin/sh
# FreeBSD
# Install packages from a pkglist

set -e

usage() {
    echo "Usage: $0 <package-list>" >&2
    exit 1
}

[ "$#" -eq 1 ] && exec < "$1" || usage

set -f
while IFS= read -r line || [ -n "$line" ]; do
    for package in $line; do
        if ! pkg query '%n' "$package" >/dev/null 2>&1; then
            echo "Installing $package..."
            sudo pkg install -y "$package"
        else
            echo "$package is already installed, skipping."
        fi
    done
done
sudo -k
