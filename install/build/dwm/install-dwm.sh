#!/bin/sh
set -e

# Configuration
DWM_DIR="${HOME}/repos/dotfiles/install/build/dwm"
BIN_DIR="$DWM_DIR/bin"

case $(uname -s) in
    OpenBSD|FreeBSD) do=doas ;;
    *) do=sudo ;;
esac

$do mkdir -p /opt/dwm
$do rm -f /opt/dwm/*
$do cp -f "$BIN_DIR/dwm-6."[0-9] /opt/dwm/
$do ln -sf /opt/dwm/dwm-6.* /usr/local/bin/dwm

echo "Created symlink for dwm"
