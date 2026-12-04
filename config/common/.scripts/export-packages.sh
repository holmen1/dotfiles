#!/bin/sh

set -e

DOTFILES_DIR=$HOME/repos/dotfiles
. "$DOTFILES_DIR/install/hosts/scripts/host-profile.sh"
if ! select_host packages; then
    echo "Error: package export is not supported on this OS or distribution" >&2
    exit 1
fi

load_host_profile
validate_package_manager
EXPORT_MANAGER="$OS_SCRIPTS_DIR/export-${package_manager}.sh"
[ -x "$EXPORT_MANAGER" ] || {
    echo "Error: package exporter '$EXPORT_MANAGER' is not executable" >&2
    exit 1
}
if [ "$package_manager" = brew ]; then
    "$EXPORT_MANAGER"
else
    "$EXPORT_MANAGER" "$OS_PKG_DIR" "$profile_hostname"
fi
