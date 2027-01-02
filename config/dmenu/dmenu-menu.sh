#!/bin/sh
# dmenu-menu: Unified menu for system (Artix)

SCRIPTS=$HOME/.scripts
CONF_DIR=$HOME/repos/dotfiles/config
XKB_STATE=$HOME/.cache/xkb-layout

# Font detection
#fc-list | grep -qi "JetBrainsMono Nerd Font" \
FONT="Liberation Mono-18"
# NB ignore globbing warning, breaks dmenu if using

# Print the section between matching help markers, excluding the markers and blank lines.
help_section() {
    awk -v name="$1" '
        $0 == "# BEGIN dmenu " name || $0 == "<!-- BEGIN dmenu " name " -->" { show=1; next }
        $0 == "# END dmenu " name || $0 == "<!-- END dmenu " name " -->" { show=0; exit }
        show && NF { print }
    ' "$2"
}

current_xkb=$(cat "$XKB_STATE" 2>/dev/null || echo "se")
battery_level=$("$SCRIPTS"/monitor-battery.sh --get-level)
ssid=$("$SCRIPTS"/monitor-wifi.sh --get-ssid)
vpn=$("$SCRIPTS"/monitor-vpn.sh --get-location)

# Tray: keyboard, wifi, vpn and battery status
# Main menu: Exit, Wifi or Help
# shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
category=$(printf "Exit\nNetwork\nHelp" | timeout 4s dmenu -i -p "x[$current_xkb] w[$ssid] v[$vpn] b[$battery_level%]" \
$DMENU_COLORS \
-fn "$FONT")

case "$category" in
  "Help")
    # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
    app=$(printf "XKB\nlf\nXmonad\nwifi\nbash\nnvim" | dmenu -i -p "App:" $DMENU_COLORS -fn "$FONT")
    case "$app" in
      "XKB")
        # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
        help_section xkb "$CONF_DIR/xkb/README.md" | timeout 12s dmenu -l 29 -p "XKB Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "Xmonad")
        # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
        help_section xmonad "$CONF_DIR/xmonad/README.md" | timeout 12s dmenu -l 25 -i -p "XMonad Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "lf")
        # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
        help_section lf "$CONF_DIR/lf/README.md" | timeout 12s dmenu -l 24 -i -p "lf Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "wifi")
        # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
        "$SCRIPTS"/monitor-wifi.sh --help | timeout 12s dmenu -l 7 -p "wifi Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "bash")
        # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
        help_section git "$CONF_DIR/common/.config/dotfiles-shell/git-aliases.sh" | timeout 12s dmenu -l 25 -p "git Help" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
      "nvim")
        # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
        echo "<leader>sk" | timeout 2s dmenu -l 7 -p "Search Keymaps" \
		$DMENU_HELP_COLORS -fn "$FONT" ;;
    esac ;;
  "Network")
    # shellcheck disable=SC2086 # DMENU color variables intentionally split into separate arguments.
    net=$(printf "WiFi\nVPN" | dmenu -i -p "Net:" $DMENU_COLORS -fn "$FONT")
    case "$net" in
      "WiFi") "$CONF_DIR"/dmenu/dmenu-wifi.sh ;;
      "VPN")  "$CONF_DIR"/dmenu/dmenu-vpn.sh ;;
    esac ;;
  "Exit")
    "$CONF_DIR"/dmenu/dmenu-logout.sh ;;
esac
