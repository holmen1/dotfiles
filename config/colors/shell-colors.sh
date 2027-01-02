# shellcheck shell=sh
# Shell colors, sourced directly from the repository; this file is not stowed.
# Numeric xterm-256 codes; Bash and Zsh apply their own prompt escapes.

export AMBER_DIM=94         # user@host
export AMBER_DIR=222        # current directory
export AMBER_GIT=172        # git branch
export AMBER_OK=214         # prompt symbol after success
export AMBER_ERR=167        # prompt symbol after failure; dirty-repo marker
export AMBER_ARCHIVE=130    # archives

export LS_COLORS="di=1;38;5;${AMBER_OK}:ln=38;5;${AMBER_DIR}:ex=38;5;${AMBER_GIT}:or=38;5;${AMBER_ERR}:*.sh=38;5;${AMBER_GIT}:*.tar=38;5;${AMBER_ARCHIVE}:*.gz=38;5;${AMBER_ARCHIVE}:*.tgz=38;5;${AMBER_ARCHIVE}:*.xz=38;5;${AMBER_ARCHIVE}:*.zst=38;5;${AMBER_ARCHIVE}:*.bz2=38;5;${AMBER_ARCHIVE}:*.zip=38;5;${AMBER_ARCHIVE}:*.7z=38;5;${AMBER_ARCHIVE}"
export GREP_COLORS="ms=1;38;5;${AMBER_OK}:fn=38;5;${AMBER_DIR}:ln=38;5;${AMBER_DIM}"

# BSD/macOS ls -G (8 colors): dirs bold yellow, links yellow, executables brown
export CLICOLOR=1
export LSCOLORS=Dxdxcxdxdxegedabagacad

## Used in dmenu scripts
export DMENU_COLORS="-nb #1c1c1c -nf #d9a441 -sb #d9a441 -sf #1c1c1c"
export DMENU_HELP_COLORS="-nb #1c1c1c -nf #d9a441 -sb #1c1c1c -sf #d9a441"

## Default (plain/unstyled) terminal foreground via OSC 10.
case $- in
    *i*)
        printf '\033]10;#e8cfa8\007'
        ;;
esac
