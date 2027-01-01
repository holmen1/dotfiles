#!/bin/sh

DOTFILES_DIR=$HOME/repos/dotfiles
HOST_PROFILE=$DOTFILES_DIR/install/host-profile.sh
HOST_CONFIG=$("$HOST_PROFILE" config)
if [ -r "$HOST_CONFIG" ]; then
    . "$HOST_CONFIG"
fi
SSH_DIR=$HOME/.ssh
PRIVATE_KEY=$SSH_DIR/id_ed25519
PUBLIC_KEY=$PRIVATE_KEY.pub

passed=0
failed=0
warnings=0

ok()   { printf '[ok] %s\n' "$1"; passed=$((passed + 1)); }
fail() { printf '[FAIL] %s\n' "$1"; failed=$((failed + 1)); }
warn() { printf '[warn] %s\n' "$1"; warnings=$((warnings + 1)); }

linked() {
    case " $packages " in
        *" $1 "*) return 0 ;;
        *) return 1 ;;
    esac
}

check_command() {
    if command -v "$1" >/dev/null 2>&1; then
        ok "$1"
    else
        fail "$1 not found"
    fi
}

check_file() {
    if [ -f "$1" ]; then
        ok "$1"
    else
        fail "$1 not found"
    fi
}

check_link() {
    if [ -L "$1" ] && [ -e "$1" ]; then
        ok "$1"
    else
        fail "$1 is not a valid symlink"
    fi
}

file_mode() {
    case "$(uname -s)" in
        OpenBSD|FreeBSD|Darwin) stat -f '%Lp' "$1" ;;
        Linux) stat -c '%a' "$1" ;;
        *) return 1 ;;
    esac
}

printf 'Sanity check: %s (%s)\n' "$HOSTNAME" "$OS"

# Host profile
if [ -z "${terminal-}" ] || [ -z "${window_manager-}" ] || [ -z "${xkb_layout-}" ] ||
   [ -z "${packages-}" ]; then
    fail "invalid host configuration '$HOST_CONFIG'"
else
    ok "$HOST_CONFIG"
fi
[ -n "$terminal" ] && check_command "$terminal"
[ -n "$window_manager" ] && check_command "$window_manager"

# X session
check_command startx
check_command Xorg
check_link "$HOME/.xinitrc"
check_command xbindkeys
check_link "$HOME/.xbindkeysrc"
check_command dmenu-menu

# Services named in the host profile
for service in ${services-}; do
    if rc-service "$service" status >/dev/null 2>&1; then
        ok "$service running"
    else
        warn "$service not running"
    fi
done

# Stow packages selected by the host profile
if linked xmonad; then
    check_file "$HOME/.config/xmonad/xmonad.hs"
fi

if linked bash; then
    check_command bash
    check_link "$HOME/.bashrc"
fi

if linked nvim; then
    check_command nvim
    check_file "$HOME/.config/nvim/init.lua"
fi

if linked xkb; then
    check_command xkb-toggle
    if [ -f "$HOME/.cache/custom-keymap.xkb" ]; then
        ok "Custom XKB keymap"
    else
        warn "Custom XKB keymap not found"
    fi
fi

if linked lf; then
    check_command lf
    check_file "$HOME/.config/lf/lfrc"
fi

# Git and SSH
check_command git
if git config --global user.name >/dev/null 2>&1 &&
    git config --global user.email >/dev/null 2>&1; then
    ok "Git identity configured"
else
    warn "Git identity not configured"
fi

if [ -d "$SSH_DIR" ]; then
    ok "$SSH_DIR"
else
    fail "$SSH_DIR not found"
fi
check_file "$PRIVATE_KEY"
check_file "$PUBLIC_KEY"

if [ -d "$SSH_DIR" ]; then
    ssh_dir_mode=$(file_mode "$SSH_DIR") || ssh_dir_mode=
    ssh_dir_mode=${ssh_dir_mode#0}
    if [ "$ssh_dir_mode" = 700 ]; then
        ok "$SSH_DIR permissions"
    else
        fail "$SSH_DIR permissions are ${ssh_dir_mode:-unknown}; expected 700"
    fi
fi

if [ -f "$PRIVATE_KEY" ]; then
    key_mode=$(file_mode "$PRIVATE_KEY") || key_mode=
    key_mode=${key_mode#0}
    case "$key_mode" in
        400|600) ok "$PRIVATE_KEY permissions" ;;
        *) fail "$PRIVATE_KEY permissions are ${key_mode:-unknown}; expected 400 or 600" ;;
    esac
fi

check_command ssh
if command -v ssh >/dev/null 2>&1 && [ -f "$PRIVATE_KEY" ]; then
    github_response=$(ssh -T -o BatchMode=yes -o ConnectTimeout=10 \
        -o IdentitiesOnly=yes -i "$PRIVATE_KEY" git@github.com 2>&1) || true
    case "$github_response" in
        *"successfully authenticated"*)
            ok "SSH key is recognized by GitHub"
            ;;
        *)
            detail=$(printf '%s\n' "$github_response" | head -n 1)
            fail "GitHub did not authenticate $PRIVATE_KEY${detail:+: $detail}"
            ;;
    esac
else
    fail "GitHub did not authenticate $PRIVATE_KEY"
fi

printf '\nPassed: %s  Failed: %s  Warnings: %s\n' "$passed" "$failed" "$warnings"
[ "$failed" -eq 0 ]
