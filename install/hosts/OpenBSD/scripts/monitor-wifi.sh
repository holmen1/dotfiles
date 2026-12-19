#!/bin/sh
# monitor-wifi: A suckless script to monitor and manage WiFi.
set -e

# Determine WiFi interface
IFACE=$(ifconfig wlan 2>/dev/null | head -1 | cut -d: -f1)
# Set WiFi info and state
# OpenBSD
INFO=$(ifconfig "$IFACE" 2>/dev/null)
STATE=$(printf '%s' "$INFO" | awk '/status:/{print $2}' | sed 's/active/connected/')
POWERED=$(printf '%s' "$INFO" | grep -q 'flags=.*[<,]UP[,>]' && echo "on" || echo "off")

# Monitor WiFi if no argument provided
if [ -z "$1" ]; then
    if [ -z "$IFACE" ]; then
        notify-send -u normal "Network" "No wireless interface found" -i network-wireless-offline
        exit 0
    fi

    if [ "$STATE" != "connected" ]; then
        if [ "$POWERED" = "on" ]; then
            notify-send -u normal -t 150000 "WiFi Help" "WiFi enabled but not connected" -i network-wireless-disconnected
        else
            notify-send -u critical "Network" "WiFi is disabled" -i network-wireless-offline
        fi
    fi
    exit 0
fi

# --- Functions for dmenu ---
get_ssid() {
    if [ -z "$IFACE" ]; then echo ""; exit 1; fi
    if [ "$STATE" != "connected" ]; then echo ""; exit 1; fi
    printf '%s' "$INFO" | awk '/ieee80211/{print $3}' | tr -d '"'
}

scan() {
    if [ -z "$IFACE" ]; then echo "No wireless interface found"; exit 1; fi
    doas ifconfig "$IFACE" up >/dev/null 2>&1
    sleep 1
    results=$(ifconfig "$IFACE" scan) || return 1
    printf '%s\n' "$results" | awk '$1 == "nwid" {print $2}' | sort -u
}

connect() {
    [ -n "$1" ] || return 1
    doas ifconfig "$IFACE" nwid "$1" up || return 1
    notify-send "WiFi" "Connecting to $1"
}

disconnect() {
    doas ifconfig "$IFACE" down || return 1
    notify-send "WiFi" "Disconnected"
}

restart() {
    doas sh /etc/netstart "$IFACE" || return 1
    notify-send "WiFi" "Restarting"
}

help() {
    cat <<'EOF'
Find interfaces: ifconfig
Scan: ifconfig iwm0 scan
Add networks: /etc/hostname.iwm0
doas sh /etc/netstart iwm0
EOF
}

# --- Main ---
case "$1" in
    --get-ssid)
        get_ssid
        ;;
    --scan)
        scan
        ;;
    --connect)
        connect "$2"
        ;;
    --disconnect)
        disconnect
        ;;
    --restart)
        restart
        ;;
    --help)
        help
        ;;
esac

