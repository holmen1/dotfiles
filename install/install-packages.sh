#!/bin/sh

set -e

usage() {
    echo "Usage: $0 [--pre|--post|--foreign]" >&2
    exit 1
}

[ "$#" -le 1 ] || usage
case "${1---post}" in
    --pre|--post|--foreign) ;;
    *) usage ;;
esac

DOTFILES_DIR=$HOME/repos/dotfiles
HOST_PROFILE=$DOTFILES_DIR/install/host-profile.sh
HOST_CONFIG=$("$HOST_PROFILE" config)
OS_SCRIPTS_DIR=$("$HOST_PROFILE" scripts)
OS_PKG_DIR=$("$HOST_PROFILE" packages)
HOSTNAME=$(hostname -s)
. "$HOST_CONFIG"
INSTALL_MANAGER="$OS_SCRIPTS_DIR/install-${package_manager}.sh"
[ -x "$INSTALL_MANAGER" ] || {
    echo "Error: package installer '$INSTALL_MANAGER' is not executable" >&2
    exit 1
}

if [ "$package_manager" = brew ]; then
    case "${1---post}" in
        --post) exec "$INSTALL_MANAGER" ;;
        *)
            echo "Error: Homebrew uses a single Brewfile; only --post is supported." >&2
            exit 1
            ;;
    esac
fi

case "${1---post}" in
    --pre)
        package_list="${OS_PKG_DIR}/${HOSTNAME}-pre.list"
        ;;
    --post)
        package_list="${OS_PKG_DIR}/${HOSTNAME}-post.list"
        ;;
    --foreign)
        package_list="${OS_PKG_DIR}/${HOSTNAME}-foreign.list"
        ;;
esac
[ -f "$package_list" ] && [ -r "$package_list" ] || {
    echo "Error: package list '$package_list' is missing or unreadable" >&2
    exit 1
}
if grep -q '[^[:space:]]' "$package_list"; then
    :
else
    status=$?
    if [ "$status" -ne 1 ]; then
        echo "Error: could not read package list '$package_list'" >&2
        exit 1
    fi
    echo "No packages in '$package_list'; skipping."
    exit 0
fi

if [ "$OS" = Linux ] && [ "$package_manager" = pacman ] && [ "${1---post}" = --foreign ]; then
    echo "Artix foreign packages require manual installation; see '$package_list'." >&2
    exit 2
fi
"$INSTALL_MANAGER" "$package_list"
