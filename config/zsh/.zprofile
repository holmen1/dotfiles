# ~/.zprofile - login Zsh

## Interactive configuration
# Zsh automatically reads ~/.zshrc after this file for an interactive shell.
# Sourcing it here unconditionally would run it twice.

## Startup
# Auto-startx on first tty (tty1 on Linux, ttyv0 on FreeBSD)
if [[ -z $DISPLAY ]] && { [[ $(tty) = /dev/tty1 ]] ||
	                  [[ $(tty) = /dev/ttyv0 ]] ||
                          [[ $(tty) = /dev/ttyC0 ]]; }; then
    # Zsh reads .zprofile before .zshrc; load interactive settings before exec.
    [[ -f ~/.zshrc ]] && . ~/.zshrc

    clear
    echo ""
    fastfetch --logo "none"
    echo ""

    for i in 6 5 4 3 2 1; do
        # Force output flush and overwrite the same line
        printf "\rStarting X in %s... Press Ctrl+C to abort" "$i"
        sleep 1
    done

    # Clear the countdown line and show final message
    printf "\rStarting X now...                          \n"
    sleep 0.5

    # Clear terminal completely before starting X to prevent artifacts
    clear
    # XLibre on FreeBSD needs a kept tty so libseat stays active on first start.
    exec startx -- -keeptty
fi
