#!/bin/sh
set -e

# Configuration
ST_DIR="${HOME}/repos/dotfiles/install/build/st"
BIN_DIR="$ST_DIR/bin"

case $(uname -s) in
    OpenBSD|FreeBSD) do=doas ;;
    *) do=sudo ;;
esac

$do mkdir -p /opt/st
$do rm -f /opt/st/*
$do cp -f "$BIN_DIR/st-0.9."[0-9] /opt/st/
$do ln -sf /opt/st/st-0.9.* /usr/local/bin/st

echo "Created symlink for st"
