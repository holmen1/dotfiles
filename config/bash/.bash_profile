#
# ~/.bash_profile
#

[[ -f ~/.bashrc ]] && . ~/.bashrc

echo -n ""

# Auto-startx on first tty (tty1 on Linux, ttyv0 on FreeBSD)
if [[ -z $DISPLAY ]] && { [[ $(tty) = /dev/tty1 ]] ||
	                  [[ $(tty) = /dev/ttyv0 ]] ||
                          [[ $(tty) = /dev/ttyC0 ]]; }; then
    if [ -f "$HOME/.config/dotfiles-shell/startx.sh" ]; then
        # shellcheck disable=SC1091
        . "$HOME/.config/dotfiles-shell/startx.sh"
    fi
fi
