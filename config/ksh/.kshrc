case $- in
    *i*) ;;
    *) return ;;
esac

printf '\033]10;#e8cfa8\007'

set -o vi
HISTFILE=$HOME/.ksh_history
HISTSIZE=10000
HISTCONTROL=ignoredups:ignorespace

cdc() { cd "$1" && code .; }
cdv() { cd "$1" && nvim .; }
mkcd() { mkdir -p "$1" && cd "$1"; }
bak() { cp -a "$1" "$1.bak"; }
ff() { find "${2:-.}" -name "*$1*" 2>/dev/null; }
ee() { printenv "$(printf '%s' "$1" | tr '[:lower:]' '[:upper:]')"; }
hh() { "$@" --help 2>&1 | more; }

alias ll='ls -lath'
alias gg='grep'
alias ..='cd ..'
alias reboot='doas reboot'
alias shutdown='doas shutdown'
alias v='nvim'
alias c='code .'
alias less='less -R'
alias ret='echo $?'
alias s='doas '
alias pp='ping -c 4'
alias tt='tree -aL 2'

alias gs='git status --short'
alias ga='git add'
alias gaa='git add --all'
alias gcm='git commit -m'
alias gp='git push'
alias gl='git log --oneline --graph --decorate'
alias gco='git checkout'
alias gcb='git checkout -b'
alias gd='git diff'
alias gds='git diff --staged'
alias gpo='git pull origin'
alias gpr='git pull --rebase'
alias gr='git restore'
alias gcl='git clone'
alias gsta='git stash -u'
alias gstp='git stash pop'
gat() { git tag -a "$1" -m "$2"; }

__ksh_git_prompt() {
    typeset branch staged= unstaged= status
    branch=$(git symbolic-ref --quiet --short HEAD 2>/dev/null) ||
        branch=$(git rev-parse --short HEAD 2>/dev/null) || return
    git diff --no-ext-diff --quiet --ignore-submodules -- || {
        status=$?
        [ "$status" -eq 1 ] || return "$status"
        unstaged='*'
    }
    git diff --no-ext-diff --cached --quiet --ignore-submodules -- || {
        status=$?
        [ "$status" -eq 1 ] || return "$status"
        staged='+'
    }
    printf ' (%s%s%s)' "$branch" "$unstaged" "$staged"
}

PS1='\[\e[38;5;243m\]\u@\h \[\e[38;5;180m\]\W\[\e[38;5;137m\]$(__ksh_git_prompt)\[\e[38;5;179m\]\$ \[\e[0m\]'
