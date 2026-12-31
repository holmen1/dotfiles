#!/bin/sh
# Minimal XKB toggle script

HOST_PROFILE=$HOME/repos/dotfiles/install/host-profile.sh
KEYMAP="$HOME/.cache/custom-keymap.xkb"
STATE="$HOME/.cache/xkb-layout"

[ -f "$STATE" ] || { echo "Warning: $STATE not found; start X before toggling layouts." >&2; exit 1; }

if [ "$(cat "$STATE")" = "custom" ]; then
    HOST_CONFIG=$("$HOST_PROFILE" config)
    . "$HOST_CONFIG"
    [ -n "${xkb_layout-}" ] || { echo "Error: XKB layout missing from '$HOST_CONFIG'" >&2; exit 1; }
    pkill -x xcape 2>/dev/null || true
    if [ -n "${xkb_variant-}" ]; then
        setxkbmap "$xkb_layout" -variant "$xkb_variant"
    else
        setxkbmap "$xkb_layout"
    fi || { echo >&2 "Failed to restore XKB layout: $xkb_layout"; exit 1; }
    echo "$xkb_layout" > "$STATE"
else
    if ! xkbcomp -w0 "$KEYMAP" "$DISPLAY"; then
        echo >&2 "Failed to load custom XKB map: $KEYMAP"
        exit 1
    fi
    pkill -x xcape 2>/dev/null || true
    xcape -e 'Control_L=Escape' &
    echo custom > "$STATE"
fi
