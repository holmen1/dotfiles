# Minimal interactive ksh configuration for root.
# Not stowed. Copy this file to a root-owned location before using it:
#   ENV=/root/.kshrc ksh
# Or source the root-owned copy in the current ksh: . /root/.kshrc
case $- in
    *i*) ;;
    *) return ;;
esac

export PATH=/usr/sbin:/usr/bin:/sbin:/bin
umask 077
HISTFILE="$HOME/.ksh_history"
HISTSIZE=500
set -o noclobber

PS1='# '
alias ll='ls -l'
alias ..='cd ..'
alias rm='rm -i'
alias cp='cp -i'
alias mv='mv -i'
alias v='vi'
