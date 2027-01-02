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

## Shared shell configuration

The 'common' Stow package links shared shell files into ~/.config/dotfiles-shell/:

- git-aliases.sh: Git aliases used by Bash, ksh, and zsh, and shown by dmenu's Git help.
- colors.sh: terminal and dmenu colors shared by Bash and ksh.
- startx.sh: countdown before Bash or ksh starts X; each login profile keeps its own startup conditions.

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

OpenBSD's `.kshrc` uses vi mode and stores history in `~/.ksh_history`.
`HISTCONTROL=ignoredups:ignorespace` ignores consecutive duplicates and
commands beginning with a space; it does not erase older duplicates. Tab
completion and history navigation follow ksh's vi bindings rather than Bash
readline's bindings.

The ksh shortcuts use `doas` instead of `sudo`. OpenBSD's base `ls`, `grep`,
and `diff` do not use the Bash GNU color flags. The ksh `ee` function reads
exported environment variables; Bash's version also reads shell variables.
The Bash-specific `ss` shortcut is not included in ksh.

## Search

```sh
find /path/to/search -name "*.txt" -exec grep "search term" {} \;
```

## Terminal colors

Preview 256-color values used by the palette
([colors README](../config/colors/README.md)):

```sh
for i in 179 173 185 187; do printf '\e[38;5;%dm %3d ██\e[0m\n' "$i" "$i"; done
```

## See also

Command blocks that belong with a procedure, not here:

- X11 process and debug commands: [x11.md](x11.md)
- XKB keymap checks: [config/xkb/README.md](../config/xkb/README.md)
- Build fetch and compile patterns: [build.md](build.md)

