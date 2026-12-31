#!/bin/sh
# dmenu-menu: Unified menu for system (Artix)

SCRIPTS=$HOME/.scripts
CONF_DIR=$HOME/repos/dotfiles/config
XKB_STATE=$HOME/.cache/xkb-layout

# Font detection
#fc-list | grep -qi "JetBrainsMono Nerd Font" \
FONT="Liberation Mono-18"
# NB ignore globbing warning, breaks dmenu if using

current_xkb=$(cat "$XKB_STATE" 2>/dev/null || echo "se")
battery_level=$("$SCRIPTS"/monitor-battery.sh --get-level)
ssid=$("$SCRIPTS"/monitor-wifi.sh --get-ssid)
vpn=$("$SCRIPTS"/monitor-vpn.sh --get-location)

# Tray: keyboard, wifi, vpn and battery status
# Main menu: Exit, Wifi or Help
category=$(printf "Exit\nNetwork\nHelp" | timeout 4s dmenu -i -p "x[$current_xkb] w[$ssid] v[$vpn] b[$battery_level%]" \
$DMENU_COLORS \
-fn "$FONT")

case "$category" in
  "Help")
    app=$(printf "XKB\nlf\nXmonad\nwifi\nbash\nnvim" | dmenu -i -p "App:" $DMENU_COLORS -fn "$FONT")
    case "$app" in
      "XKB")
        sed -n 9,37p "$CONF_DIR/xkb/README.md" | timeout 12s dmenu -l 29 -p "XKB Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "Xmonad")
        sed -n 12,41p "$CONF_DIR/xmonad/README.md" | timeout 12s dmenu -l 25 -i -p "XMonad Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "lf")
        sed -n 14,41p "$CONF_DIR/lf/README.md" | timeout 12s dmenu -l 24 -i -p "lf Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "wifi")
        "$SCRIPTS"/monitor-wifi.sh --help | timeout 12s dmenu -l 7 -p "wifi Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "bash")
        sed -n 51,74p "$CONF_DIR/bash/.bashrc" | timeout 12s dmenu -l 25 -p "git Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "nvim")
        echo "<leader>sk" | timeout 2s dmenu -l 7 -p "Search Keymaps" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
    esac ;;
  "Network")
    net=$(printf "WiFi\nVPN" | dmenu -i -p "Net:" $DMENU_COLORS -fn "$FONT")
    case "$net" in
      "WiFi") "$CONF_DIR"/dmenu/dmenu-wifi.sh ;;
      "VPN")  "$CONF_DIR"/dmenu/dmenu-vpn.sh ;;
    esac ;;
  "Exit")
    "$CONF_DIR"/dmenu/dmenu-logout.sh ;;
esac
