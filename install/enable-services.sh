#!/bin/sh

set -e

HOST_PROFILE=$HOME/repos/dotfiles/install/host-profile.sh
HOST_CONFIG=$("$HOST_PROFILE" config)
OS_SCRIPTS_DIR=$("$HOST_PROFILE" scripts)
ENABLE=$OS_SCRIPTS_DIR/enable-service.sh
. "$HOST_CONFIG"

set -f
for service in ${services-}; do
    "$ENABLE" "$service"
done
sudo -k

