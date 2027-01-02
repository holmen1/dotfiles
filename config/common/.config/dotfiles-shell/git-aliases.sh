# shellcheck shell=sh
# Git aliases shared by bash, ksh, and zsh.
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
