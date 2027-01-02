#!/bin/sh

set -e

DOTFILES_DIR=$HOME/repos/dotfiles
HOST_PROFILE=$DOTFILES_DIR/install/host-profile.sh
HOST_SCRIPTS_DIR=$DOTFILES_DIR/install
BUILD_DIR=$DOTFILES_DIR/install/build

HOST_CONFIG=$("$HOST_PROFILE" config)
. "$HOST_CONFIG"

prompt() {
    printf '%s' "$1"
    IFS= read -r ans || ans=
}

failed=0
run() {
    "$@" || {
        status=$?
        echo "Warning: $1 failed (exit $status)." >&2
        failed=1
        return "$status"
    }
}

echo "$HOST_CONFIG"
prompt "Install package list? [y/N] "
case "$ans" in
    [Yy]*) run "$HOST_SCRIPTS_DIR/install-packages.sh" --post || : ;;
esac

prompt "Install foreign packages? [y/N] "
case "$ans" in
    [Yy]*) run "$HOST_SCRIPTS_DIR/install-packages.sh" --foreign || : ;;
esac

prompt "Link dotfiles? [y/N] "
case "$ans" in
    [Yy]*) run "$HOST_SCRIPTS_DIR/link_config.sh" "$HOST_CONFIG" || : ;;
esac

if [ -n "${window_manager-}" ]; then
    prompt "Build $window_manager? [y/N] "
    case "$ans" in
        [Yy]*)
            run "$BUILD_DIR/$window_manager/build-$window_manager.sh" || : ;;
    esac

    prompt "Install $window_manager? [y/N] "
    case "$ans" in
        [Yy]*)
            run "$BUILD_DIR/$window_manager/install-$window_manager.sh" || :
            ;;
    esac
fi

if [ -n "${xkb_layout-}" ]; then
    prompt "Build xkb keymap? [y/N] "
    case "$ans" in
        [Yy]*)
            if run "$BUILD_DIR/xkb/build-xkb.sh" "$xkb_layout"; then
                echo "Built xkb keymap"
            fi
            ;;
    esac
fi

if [ -n "${window_manager-}" ] || [ -n "${xkb_layout-}" ]; then
    prompt "Link menu and xkbtoggle? [y/N] "
    case "$ans" in
        [Yy]*) run "$HOST_SCRIPTS_DIR/link-system-commands.sh" || : ;;
    esac
fi

if [ -n "${services-}" ]; then
    prompt "Enable services? [y/N] "
    case "$ans" in
        [Yy]*) run "$HOST_SCRIPTS_DIR/enable-services.sh" || : ;;
    esac
fi

prompt "Run tests? [Y/n] "
case "$ans" in
    [Nn]) ;;
    *) run "$HOST_SCRIPTS_DIR/sanity-check.sh" || : ;;
esac

exit "$failed"
