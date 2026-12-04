#!/bin/sh

set -e

. "$HOME/repos/dotfiles/install/hosts/scripts/host-profile.sh"
if ! select_host; then
    echo "Error: service enablement is not supported on this OS or distribution" >&2
    exit 1
fi

case "$OS" in
    Linux)
        ENABLE=$OS_SCRIPTS_DIR/enable-service.sh
        ;;
    FreeBSD)
        ENABLE=$OS_SCRIPTS_DIR/enable-service.sh
        ;;
esac

load_host_profile
set -f
for service in ${services-}; do
    "$ENABLE" "$service"
done
sudo -k

