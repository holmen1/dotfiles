#!/bin/sh

DOTFILES_DIR=$HOME/repos/dotfiles
HOST_PROFILE=$DOTFILES_DIR/install/host-profile.sh
OS_SCRIPTS_DIR=$("$HOST_PROFILE" scripts)
exec "$OS_SCRIPTS_DIR/monitor-battery.sh" "$@"
