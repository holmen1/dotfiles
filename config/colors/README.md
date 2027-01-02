# Terminal colors — st · dmenu · lf · bash · zsh

Amber palette for **st**, **lf**, **dmenu**, Bash (Linux/BSD), and Zsh
(macOS, mac02). One amber hue family, distinguished by brightness, with rust
red as the only contrast color. No `st` `config.h` edits: 256-color escapes
plus `OSC 10`.

lf inherits `LS_COLORS` from the shared color file. dmenu uses the exported
`DMENU_*` values. Keep the OSC 10 default foreground `#e8cfa8` and the dmenu
colors as they are.

## How to apply

Shell color settings live in [shell-colors.sh](shell-colors.sh). Bash and Zsh
source `~/repos/dotfiles/config/colors/shell-colors.sh` directly from the
repository; do not stow this file. The shared file holds numeric codes,
`LS_COLORS`, `GREP_COLORS`, `CLICOLOR`/`LSCOLORS`, dmenu colors, and OSC 10.
Prompts remain in `config/bash/.bashrc` and `config/zsh/.zshrc`. Keep the
shared file POSIX compatible. The manual root ksh profile does not source
this file.

## Palette

| Role | Code | Use |
|------|------|-----|
| user@host | 94 | dim amber |
| directory | 222 | pale bright amber |
| git branch | 172 | deep orange |
| prompt `$` / `%` after success | 214 | vivid amber |
| prompt after failure; dirty marker | 167 | rust red |
| archives | 130 | dark amber |
| default text | `#e8cfa8` | OSC 10 |

`LS_COLORS`: directories bold 214, symlinks 222, executables 172, archives
130, broken links 167, `*.sh` 172. Plain files have no `fi` entry and keep
the default text tint.

`GREP_COLORS`: match bold 214, filename 222, line number 94.

BSD/macOS `ls -G` uses `CLICOLOR=1` and `LSCOLORS=Dxdxcxdxdxegedabagacad`
(directories bold yellow, links and executables brown/yellow within the
8-color limit).

## Prompt

Layout: `user@host dir (branch*)$ `

`PS1` cannot read `$?` reliably inline, so snapshot it first and prepend
that function to `PROMPT_COMMAND`:

```bash
__prompt_ec() { __ec=$?; }
PROMPT_COMMAND="__prompt_ec; __set_prompt${PROMPT_COMMAND:+; $PROMPT_COMMAND}"
```

Bash builds prompt colors with `\[\e[38;5;Nm\]` from the shared codes. The
`$` is 214 when `__ec` is 0, otherwise 167. Git dirty state stays enabled
(`GIT_PS1_SHOWDIRTYSTATE`); the branch and markers stay 172 because
`git-prompt` color hints use stock red/green.

Zsh uses the same left-side layout with `%F{n}`, `%m`, and `%1~`. There is
no `RPROMPT`. `vcs_info` colors the branch 172 and unstaged/staged markers
167. The prompt symbol is `%(?.%F{214}.%F{167})%#%f`.

## Shared file

```sh
export AMBER_DIM=94
export AMBER_DIR=222
export AMBER_GIT=172
export AMBER_OK=214
export AMBER_ERR=167
export AMBER_ARCHIVE=130

export LS_COLORS='di=1;38;5;214:ln=38;5;222:ex=38;5;172:or=38;5;167:*.sh=38;5;172:*.tar=38;5;130:*.gz=38;5;130:*.tgz=38;5;130:*.xz=38;5;130:*.zst=38;5;130:*.bz2=38;5;130:*.zip=38;5;130:*.7z=38;5;130'
export GREP_COLORS='ms=1;38;5;214:fn=38;5;222:ln=38;5;94'
export CLICOLOR=1
export LSCOLORS=Dxdxcxdxdxegedabagacad

printf '\033]10;#e8cfa8\007'

export DMENU_COLORS="-nb #1c1c1c -nf #d9a441 -sb #d9a441 -sf #1c1c1c"
export DMENU_HELP_COLORS="-nb #1c1c1c -nf #d9a441 -sb #1c1c1c -sf #d9a441"
```

## Verifying colors

```sh
for i in 94 222 172 214 167 130; do
  printf '\e[38;5;%dm %3d ██\e[0m\n' "$i" "$i"
done
```

Restart lf after changing `LS_COLORS` in the shared color file.
`.bashrc` / `.zshrc` changes apply in new shells or after sourcing the file
(the OSC 10 line re-tints the running terminal immediately).
