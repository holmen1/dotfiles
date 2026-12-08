#!/bin/sh

set -e

CONFIG_DIR=$HOME/repos/dotfiles/config
case $(uname -s) in
    OpenBSD|FreeBSD) do=doas ;;
    *) do=doas ;;
esac
$do ln -sf "$CONFIG_DIR/common/.scripts/dmenu-menu.sh" /usr/local/bin/dmenu-menu
$do ln -sf "$CONFIG_DIR/xkb/.scripts/xkb-toggle.sh" /usr/local/bin/xkb-toggle

