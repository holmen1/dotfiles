#!/bin/sh
# macOS — export installed Homebrew packages to Brewfile

set -e

BREWFILE="$HOME/repos/dotfiles/install/hosts/Darwin/Brewfile"

brew bundle dump --file="$BREWFILE" --force
echo "Exported to $BREWFILE"
