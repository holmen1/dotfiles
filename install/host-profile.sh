#!/bin/sh

OS=$(uname -s)
HOST_DIR=$HOME/repos/dotfiles/install/hosts/$OS
HOSTNAME=$(hostname -s)

case "$1" in
    config) printf '%s\n' "$HOST_DIR/$HOSTNAME.conf" ;;
    scripts) printf '%s\n' "$HOST_DIR/scripts" ;;
    packages) printf '%s\n' "$HOST_DIR/packages" ;;
    *) exit 1 ;;
esac
