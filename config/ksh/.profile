export ENV="$HOME/.kshrc"
export PATH="$HOME/.cargo/bin:$HOME/.local/bin:$PATH:/usr/sbin"

export LS_COLORS='di=38;5;179:ln=38;5;185:ex=38;5;173:fi=38;5;187:or=31;01:*.sh=38;5;173:*.hs=38;5;179:*.c=38;5;185:*.h=38;5;185'
export GREP_COLORS='ms=38;5;214:fn=38;5;180:ln=38;5;137'
export DMENU_COLORS="-nb #1c1c1c -nf #d9a441 -sb #d9a441 -sf #1c1c1c"
export DMENU_HELP_COLORS="-nb #1c1c1c -nf #d9a441 -sb #d9a441 -sf #1c1c1c"

case $- in
    *i*)
        if [ -z "${DISPLAY-}" ] && [ -z "${SSH_CONNECTION-}" ] &&
           [ "$(tty)" = /dev/ttyC0 ]; then
            clear
            echo ""
            fastfetch --logo "none"
            echo ""
            for i in 6 5 4 3 2 1; do
                printf '\rStarting X in %s... Press Ctrl+C to abort' "$i"
                sleep 1
            done
            printf '\rStarting X now...                          \n'
            sleep 0.5
            clear
            exec startx -- -keeptty
        fi
        ;;
esac
