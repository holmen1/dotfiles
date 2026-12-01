#!/bin/sh

set -e

DOTFILES_DIR=$HOME/repos/dotfiles
. "$DOTFILES_DIR/install/hosts/scripts/host-profile.sh"
if ! select_host; then
    echo "Error: package export is not supported on this OS or distribution" >&2
    exit 1
fi

load_host_profile
EXPORT_MANAGER="$OS_SCRIPTS_DIR/export-${package_manager}.sh"
"$EXPORT_MANAGER" "$OS_PKG_DIR" "$profile_hostname"

