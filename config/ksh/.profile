export ENV="$HOME/.kshrc"
export PATH="$HOME/.cargo/bin:$HOME/.local/bin:$PATH:/usr/sbin"

if [ -f "$HOME/.config/dotfiles-shell/colors.sh" ]; then
    # shellcheck disable=SC1091
    . "$HOME/.config/dotfiles-shell/colors.sh"
fi
export DMENU_HELP_COLORS="-nb #1c1c1c -nf #d9a441 -sb #d9a441 -sf #1c1c1c"

case $- in
    *i*)
        if [ -z "${DISPLAY-}" ] && [ -z "${SSH_CONNECTION-}" ] &&
           [ "$(tty)" = /dev/ttyC0 ]; then
            if [ -f "$HOME/.config/dotfiles-shell/startx.sh" ]; then
                # shellcheck disable=SC1091
                . "$HOME/.config/dotfiles-shell/startx.sh"
            fi
        fi
        ;;
esac
