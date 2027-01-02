# Terminal colors — st · dmenu · lf · bash · zsh

Amber palette for **st**, **lf**, **dmenu**, Bash (Linux/BSD), and Zsh
(macOS, mac02). One amber hue family, distinguished by brightness, with rust
red as the only contrast color. No `st` `config.h` edits: 256-color escapes
plus `OSC 10`.

lf inherits `LS_COLORS` from the shared color file. dmenu uses the exported
`DMENU_*` values. Keep the OSC 10 default foreground `#e8cfa8` and the dmenu
colors as they are.

Ash and Ember below are unused alternatives kept for later; the active scheme
is Amber.

## Schemes at a glance

| Scheme    | Mood                              | Accent      | Background |
|-----------|-----------------------------------|-------------|------------|
| **Amber** | Retro warm CRT, red↔yellow spread | `#d9a441`   | `#1c1c1c`  |
| **Ash**   | Cool neutral gray/teal            | `#5f9ea0`   | `#1c1c1c`  |
| **Ember** | Warm amber + deep red             | `#e0913a`   | `#1c1c1c`  |

## How to apply

Shell color settings live in [shell-colors.sh](shell-colors.sh). Bash and Zsh
source `~/repos/dotfiles/config/colors/shell-colors.sh` directly from the
repository; do not stow this file. The shared file holds numeric codes,
`LS_COLORS`, `GREP_COLORS`, `CLICOLOR`/`LSCOLORS`, dmenu colors, and OSC 10.
Prompts remain in `config/bash/.bashrc` and `config/zsh/.zshrc`. Keep the
shared file POSIX compatible. The manual root ksh profile does not source
this file.

To try Ash or Ember later, copy that scheme's values into the shared file and
update the prompts to match. Their code blocks keep the older `COLOR_*`
format from `master`.

## Palette

| Role | Code | Use |
|------|------|-----|
| user@host (Bash) | 94 | dim amber |
| prompt path | 222 | pale bright amber |
| git branch | 172 | deep orange |
| prompt `$` / `%` after success | 214 | vivid amber |
| prompt after failure; dirty marker | 167 | rust red |
| ls directories | 172 | deep orange |
| ls executables / `*.sh` | 214 | yellow-amber |
| archives | 94 | dim brown |
| default text | `#e8cfa8` | OSC 10 |

`LS_COLORS`: directories bold 172, symlinks 222, executables 214, archives
94, broken links 167, `*.sh` 214. Plain files have no `fi` entry and keep
the default text tint.

`GREP_COLORS`: match bold 214, filename 222, line number 94.

macOS BSD `ls -G` cannot show 256 colors. Install GNU ls with
`brew install coreutils`; Zsh then uses `gls --color=auto` when `gls` is
present. The BSD fallback is `CLICOLOR=1` and
`LSCOLORS=Dxdxcxdxdxegedabagacad` (directories bold yellow, executables
yellow). The eleven pairs are directory, symlink, socket, pipe, executable,
block, character, setuid, setgid, sticky other-writable directory, and
other-writable directory.

## Shared role → color map

The same role uses the same value in terminal output, lf, and (where the two
dmenu slots apply) the menu. Amber is the active scheme; Ash and Ember are
unused alternatives.

| Role            | Amber              | Ash                | Ember              |
|-----------------|--------------------|--------------------|--------------------|
| Background      | `#1c1c1c` / 234    | `#1c1c1c` / 234    | `#1c1c1c` / 234    |
| Foreground      | `#e8cfa8`          | `#c6c6c6` / 251    | `#e8cfa8` / 187    |
| Accent          | 214                | `#5f9ea0` / 73     | `#e0913a` / 173    |
| Directory       | 172                | `#5f9ea0` / 73     | `#e0913a` / 173    |
| Symlink (ln)    | 222                | `#87afaf` / 109    | `#d7b060` / 179    |
| Executable (ex) | 214                | `#5f87af` / 67     | `#c0562e` / 166    |
| Orphan (or)     | 167                | red `31;01`        | red `31;01`        |
| Prompt OK       | 214                | `#5f9ea0` / 73     | `#e0913a` / 173    |
| Prompt ERR      | 167                | `#af5f5f` / 131    | `#a23b2a` / 124    |

## Prompt

Bash layout: `user@host dir (branch*)$ `

Zsh layout: `~/full/path (branch*)% `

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

Zsh shows `%~` in 222, with no user@host and no `RPROMPT`. `vcs_info` colors
the branch 172 and unstaged/staged markers 167. The prompt symbol is
`%(?.%F{214}.%F{167})%#%f`.

## Shared file

```sh
export AMBER_DIM=94
export AMBER_DIR=222
export AMBER_GIT=172
export AMBER_OK=214
export AMBER_ERR=167

export LS_COLORS='di=1;38;5;172:ln=38;5;222:ex=38;5;214:or=38;5;167:*.sh=38;5;214:*.tar=38;5;94:*.gz=38;5;94:*.tgz=38;5;94:*.xz=38;5;94:*.zst=38;5;94:*.bz2=38;5;94:*.zip=38;5;94:*.7z=38;5;94'
export GREP_COLORS='ms=1;38;5;214:fn=38;5;222:ln=38;5;94'
export CLICOLOR=1
export LSCOLORS=Dxdxcxdxdxegedabagacad

printf '\033]10;#e8cfa8\007'

export DMENU_COLORS="-nb #1c1c1c -nf #d9a441 -sb #d9a441 -sf #1c1c1c"
export DMENU_HELP_COLORS="-nb #1c1c1c -nf #d9a441 -sb #1c1c1c -sf #d9a441"
```

## Ash

Unused alternative. Cool neutral gray with a teal accent — calm, low-fatigue,
good for long sessions. Same structure, cool hues.

### bash

```bash
export COLOR_RESET='\[\e[0m\]'
export COLOR_USER='\[\e[38;5;245m\]'        # gray
export COLOR_PATH='\[\e[38;5;109m\]'        # muted teal-gray path
export COLOR_GIT='\[\e[38;5;108m\]'         # sage
export COLOR_PROMPT_OK='\[\e[38;5;73m\]'    # teal — $ ok
export COLOR_PROMPT_ERR='\[\e[38;5;131m\]'  # dusty red — $ error

export LS_COLORS='di=38;5;73:ln=38;5;109:ex=38;5;67:fi=38;5;251:or=31;01:*.sh=38;5;67:*.py=38;5;73:*.js=38;5;109'
export GREP_COLORS='ms=38;5;73:fn=38;5;109:ln=38;5;108'

printf '\e]10;#c6c6c6\a'
printf '\e]11;#1c1c1c\a'

export DMENU_COLORS="-nb #1c1c1c -nf #5f9ea0 -sb #5f9ea0 -sf #1c1c1c"
export DMENU_HELP_COLORS="-nb #1c1c1c -nf #5f9ea0 -sb #1c1c1c -sf #5f9ea0"

export PS1="${COLOR_USER}\u@\h ${COLOR_PATH}\W${COLOR_GIT}\$(__git_ps1 ' (%s)')\[\e[38;5;\$([ \"\$__ec\" = 0 ] && echo 73 || echo 131)m\]\$ ${COLOR_RESET}"
```

## Ember

Unused alternative. Warmest of the three — amber accent with deep-red weight.
A touch more saturated than Amber, still no green.

### bash

```bash
export COLOR_RESET='\[\e[0m\]'
export COLOR_USER='\[\e[38;5;243m\]'
export COLOR_PATH='\[\e[38;5;180m\]'
export COLOR_GIT='\[\e[38;5;173m\]'
export COLOR_PROMPT_OK='\[\e[38;5;173m\]'   # amber — $ ok
export COLOR_PROMPT_ERR='\[\e[38;5;124m\]'  # deep red — $ error

export LS_COLORS='di=38;5;173:ln=38;5;179:ex=38;5;166:fi=38;5;187:or=31;01:*.sh=38;5;166:*.py=38;5;173:*.js=38;5;179'
export GREP_COLORS='ms=38;5;173:fn=38;5;180:ln=38;5;179'

printf '\e]10;#e8cfa8\a'
printf '\e]11;#1c1c1c\a'

export DMENU_COLORS="-nb #1c1c1c -nf #e0913a -sb #e0913a -sf #1c1c1c"
export DMENU_HELP_COLORS="-nb #1c1c1c -nf #e0913a -sb #1c1c1c -sf #e0913a"

export PS1="${COLOR_USER}\u@\h ${COLOR_PATH}\W${COLOR_GIT}\$(__git_ps1 ' (%s)')\[\e[38;5;\$([ \"\$__ec\" = 0 ] && echo 173 || echo 124)m\]\$ ${COLOR_RESET}"
```

## Verifying colors

```sh
for i in 94 222 172 214 167; do
  printf '\e[38;5;%dm %3d ██\e[0m\n' "$i" "$i"
done
```

Restart lf after changing `LS_COLORS` in the shared color file.
`.bashrc` / `.zshrc` changes apply in new shells or after sourcing the file
(the OSC 10 line re-tints the running terminal immediately).
