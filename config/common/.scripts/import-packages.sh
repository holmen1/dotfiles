#!/bin/sh

set -e

usage() {
    echo "Usage: $0 [--pre|--post|--foreign]" >&2
    exit 1
}

[ "$#" -le 1 ] || usage
case "${1---packages}" in
    --pre|--post|--foreign) ;;
    *) usage ;;
esac

DOTFILES_DIR=$HOME/repos/dotfiles
. "$DOTFILES_DIR/install/hosts/scripts/host-profile.sh"
if ! select_host; then
    echo "Error: package import is not supported on this OS or distribution" >&2
    exit 1
fi

load_host_profile
INSTALL_MANAGER="$OS_SCRIPTS_DIR/install-${package_manager}.sh"

case "${1---post}" in
    --pre)
	package_list="${OS_PKG_DIR}/${profile_hostname}-pre.pkg"
	;;
    --post)
	package_list="${OS_PKG_DIR}/${profile_hostname}-post.pkg"
	;;
    --foreign)
	package_list="${OS_PKG_DIR}/${profile_hostname}-foreign.pkg"
	;;
esac
case "$package_list" in
    *[![:space:]]*) ;;
    *)
	echo "No packages in selected group; skipping."
	exit 0
	;;
esac
"$INSTALL_MANAGER" "$package_list"

