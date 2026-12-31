#!/bin/sh

set -e

DOTFILES_DIR=$HOME/repos/dotfiles
HOST_PROFILE=$DOTFILES_DIR/install/host-profile.sh
HOST_CONFIG=$("$HOST_PROFILE" config)
OS_SCRIPTS_DIR=$("$HOST_PROFILE" scripts)
OS_PKG_DIR=$("$HOST_PROFILE" packages)
HOSTNAME=$(hostname -s)
. "$HOST_CONFIG"
EXPORT_MANAGER="$OS_SCRIPTS_DIR/export-${package_manager}.sh"
[ -x "$EXPORT_MANAGER" ] || {
    echo "Error: package exporter '$EXPORT_MANAGER' is not executable" >&2
    exit 1
}
if [ "$package_manager" = brew ]; then
    "$EXPORT_MANAGER"
else
    "$EXPORT_MANAGER" "$OS_PKG_DIR" "$HOSTNAME"
fi
