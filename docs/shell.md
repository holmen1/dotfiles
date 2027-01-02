# Shell commands

Handy shell one-liners. Topic-specific procedures (install, networking, X11
debugging, builds) stay in their own pages; this page is the reusable bits.

## Get and write image

```bash
# Download ISO and signature
wget image.iso
wget image.iso.sig

# Import distributor key (one-time)
gpg --recv-keys DISTRIBUTOR_KEYID

# Verify signature
gpg --verify image.iso.sig image.iso
gpg --auto-key-retrieve --verify artix-base-openrc-20260402-x86_64.iso.sig artix-base-openrc-20260402-x86_64.iso
```

macOS USB prep example:

```bash
diskutil list
diskutil unmountDisk /dev/disk4
sudo dd bs=4M if=artix-base-openrc-20260402-x86_64.iso of=/dev/disk4 status=progress oflag=sync
```

## Mount and unmount

### USB

```sh
lsblk
sudo mkdir -p /mnt/usb
sudo mount /dev/sdX1 /mnt/usb
sudo umount /mnt/usb
```

Replace `sdX1` with the partition shown by `lsblk`.

### Recursive unmount

Used when leaving a chroot or rescue mount tree (see the
[Artix ISO rescue path](artix-post-install.md#iso-rescue-path-if-the-boot-path-fails)):

```sh
umount -R /mnt
```

## Console TTY

- `Ctrl+Alt+F2` through `Ctrl+Alt+F6` — switch to a TTY
- `Ctrl+Alt+F7` — return to the X session

Once at a TTY:

```sh
ps aux | grep X           # check if X is running
pkill -9 X                # kill a stuck X server
startx                    # restart the X session
```

```bash
loadkeys sv-latin1                                      # sv + -> us -
TERM=linux-m                                            # monochrome
setfont /usr/share/kbd/consolefonts/solar24x32.psfu.gz  # larger font
setfont -R                                              # reset
```
List installed terminfo: `toe [-a]`

## Shell profile layout

Bash is the shell for Linux and BSD. Zsh is the macOS shell for mac02, which
uses neither X nor the common scripts. Each has its own self-contained
configuration:

| Shell | Login file | Interactive file |
|---|---|---|
| Bash (Linux/BSD) | `config/bash/.bash_profile` | `config/bash/.bashrc` |
| Zsh (macOS, mac02) | — | `config/zsh/.zshrc` |

Both interactive files use this order: environment and PATH, history, options,
colors, prompt, aliases, and functions. `config/bash/.bash_profile` sources
`~/.bashrc` and defines the startup countdown for X, which runs only on the
local consoles listed there. Zsh reads `~/.zshrc` automatically, including in
login shells, and does not start X.

Both interactive files source `~/repos/dotfiles/config/colors/shell-colors.sh`
directly from the repository if it exists. This color file is not stowed.

The minimal ksh profile in [config/ksh](../config/ksh/README.md) is for root
and must be copied manually.

## Directory navigation

```sh
cd -                  # toggle back to the previous directory
cd "$OLDPWD" && pwd   # same, and print where you landed
```

`shopt -s autocd` is set in `.bashrc`, so a bare directory name changes into it.
OpenBSD ksh does not use this Bash setting; use `cd` there.

## History

Rerun the previous command with the first `old` replaced by `new`:

```sh
^old^new
```

`.bashrc` also sets `HISTCONTROL=ignoreboth:erasedups` (drop duplicates and
commands that start with a space) and vi-mode (`set -o vi`):

| Key | Action |
|---|---|
| Esc | Command mode |
| i | Insert mode |
| / | Search history |
| n / N | Next / previous match |
| k / j | Previous / next command |
| Up / Down | History search backward / forward |

The manual root ksh profile sets a plain `# ` prompt, a fixed system PATH,
and a few aliases. It does not start X or source the user's color file.
See [config/ksh](../config/ksh/README.md) for manual setup.

## Search

```sh
find /path/to/search -name "*.txt" -exec grep "search term" {} \;
```

## Terminal colors

Preview 256-color values used by the palette
([colors README](../config/colors/README.md)):

```sh
for i in 94 222 172 214 167 130; do printf '\e[38;5;%dm %3d ██\e[0m\n' "$i" "$i"; done
```

## See also

Command blocks that belong with a procedure, not here:

- X11 process and debug commands: [x11.md](x11.md)
- XKB keymap checks: [config/xkb/README.md](../config/xkb/README.md)
- Build fetch and compile patterns: [build.md](build.md)

