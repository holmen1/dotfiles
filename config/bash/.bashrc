# ~/.bashrc - interactive Bash
# Standardized order: environment/PATH, history, options, colors, prompt, aliases, functions.

# If not running interactively, don't do anything
[[ $- != *i* ]] && return

## Environment and PATH
# iw
export PATH=$PATH:/usr/sbin
# Custom bin usd by haskell-language-server
export PATH="$HOME/.local/bin:$PATH"
# Cargo (Rust) binary path
export PATH="$HOME/.cargo/bin:$PATH"

## History
export HISTCONTROL=ignoreboth:erasedups # Ignore duplicates and commands starting with space

## Options
# Auto cd
shopt -s autocd

# Enable vi mode in bash
set -o vi
bind -m vi-insert 'Control-l: clear-screen'
# Key | Action                  |
#-----|-------------------------|
# Esc | Switch to command mode  |
# i   | Enter insert mode       |
# /   | Search command history  |
# n   | Next search match       |
# N   | Previous search match   |
# k   | Previous command in history |
# j   | Next command in history |

# Make Tab autocomplete regardless of filename case
bind 'set completion-ignore-case on'

# Arrow key history search
bind '"\e[A": history-search-backward'
bind '"\e[B": history-search-forward'

## Colors
# shellcheck disable=SC1091
[ -f "$HOME/repos/dotfiles/config/colors/shell-colors.sh" ] && . "$HOME/repos/dotfiles/config/colors/shell-colors.sh"

## Prompt
# source git-prompt if available (tries common locations)
for p in $HOME/.scripts/git-prompt.sh /usr/share/git/completion/git-prompt.sh /etc/bash_completion.d/git-prompt.sh /mingw64/share/git/completion/git-prompt.sh; do
  [ -f "$p" ] && source "$p" && break
done
export GIT_PS1_SHOWDIRTYSTATE=1 # Show Git repository dirty state in prompt
# Snapshot $? before anything else in PROMPT_COMMAND
__prompt_ec() { __ec=$?; }
__set_prompt() {
	local pc=${AMBER_OK}
	[ "${__ec:-0}" -eq 0 ] || pc=${AMBER_ERR}
	PS1="\[\e[38;5;${AMBER_DIM}m\]\u@\h \[\e[38;5;${AMBER_DIR}m\]\W\[\e[38;5;${AMBER_GIT}m\]\$(__git_ps1 ' (%s)') \[\e[38;5;${pc}m\]\$ \[\e[0m\]"
}
PROMPT_COMMAND="__prompt_ec; __set_prompt${PROMPT_COMMAND:+; $PROMPT_COMMAND}"
__set_prompt

# GNU ls (coreutils) reads LS_COLORS; OpenBSD had no color
command -v gls >/dev/null 2>&1 && alias ls='gls --color=auto'

## Aliases
alias ll='ls -lath'
alias gg='grep --color=auto'
alias ..='cd ..'
alias reboot='sudo reboot'
alias shutdown='sudo shutdown'
alias v='nvim'
alias c='code .'
alias diff='diff --color=auto'
alias less='less -R'
alias ret='echo $?'
alias s='sudo ' # Allow alias expansion after sudo
alias pp='ping -c 4'
alias tt='tree -aL 2'

# BEGIN dmenu git
# Git Aliases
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
alias gpr='git pull --rebase' # When behind remote
alias gr='git restore'
alias gcl='git clone'
alias gsta='git stash -u'
alias gstp='git stash pop'
gat() { git tag -a "$1" -m "$2" ; } # Annotated tag
# Then: git push origin vX.X
# END dmenu git

## Functions
cdc() { # Open current directory in VSCode
	cd "$1" && code .
}
cdv() { # Open current directory in Neovim
	cd "$1" && nvim .
}
mkcd() { # Create and change into a new directory
    mkdir -p "$1" && cd "$1" || exit
}
bak() { # Create backup file
    cp -a "$1" "$1.bak"
}
ff() { # Quick file search function
    find "${2:-.}" -name "*$1*" 2>/dev/null
}
ee() { # Echo variable capitalized
    VAR=${1^^}
    echo "${!VAR}"
}
ss() { # Repeat last command with sudo
    sudo $(history -p !!)
}
hh() { "$@" --help 2>&1 | more; }
