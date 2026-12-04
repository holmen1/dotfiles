#!/bin/sh

select_host() {
    HOSTNAME=$(hostname -s) || return 1
    OS=$(uname -s) || return 1
    HOST_SELECTION=${1-setup}

    case "$HOST_SELECTION" in
        setup|packages) ;;
        *) return 1 ;;
    esac
    case "$OS:$HOST_SELECTION" in
        FreeBSD:*|Linux:*) HOST_OS_DIR=$OS ;;
        Darwin:packages)
            # `uname` reports Darwin; the profile directory is named macOS.
            HOST_OS_DIR=macOS
            ;;
        OpenBSD:packages) HOST_OS_DIR=OpenBSD ;;
        *) return 1 ;;
    esac
    set_host_paths
}

set_host_paths() {
    HOST_CONFIG=$HOME/repos/dotfiles/install/hosts/$HOST_OS_DIR/$HOSTNAME.conf
    OS_SCRIPTS_DIR=$HOME/repos/dotfiles/install/hosts/$HOST_OS_DIR/scripts
    OS_PKG_DIR=$HOME/repos/dotfiles/install/hosts/$HOST_OS_DIR/packages
}

load_host_profile() {
    if [ ! -f "$HOST_CONFIG" ]; then
        echo "Error: host configuration '$HOST_CONFIG' not found" >&2
        return 1
    fi
    unset profile_hostname profile_os profile_distribution terminal window_manager \
        xkb_layout services packages package_manager ghc_version xmonad_version xmonad_contrib_version
    . "$HOST_CONFIG"
    if [ "${profile_hostname-}" != "$HOSTNAME" ] || [ "${profile_os-}" != "$OS" ]; then
        echo "Error: hostname or OS in '$HOST_CONFIG' does not match this system" >&2
        return 1
    fi
}

validate_package_manager() {
    case "${package_manager-}" in
        ''|*[!a-zA-Z0-9_-]*)
            echo "Error: invalid or missing package manager '${package_manager-}' in '$HOST_CONFIG'" >&2
            return 1
            ;;
    esac
}
