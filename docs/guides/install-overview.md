# install

Guides for setting up environments quickly and consistently — Linux, BSD, macOS.

## Documentation map

- Full docs index: [docs/README.md](../README.md)
- Detailed post-install operations: [Artix](../artix-post-install.md) and [FreeBSD](../bsd-install.md#post-install)
- Reusable shell one-liners: [docs/shell.md](../shell.md)
- X11 startup/debugging/troubleshooting entry point: [docs/x11.md](../x11.md)
- Build conventions and component map: [docs/build.md](../build.md)

## Host profiles and package lists

The short hostname and OS select `install/hosts/<OS>/<hostname>.conf`.
Its `package_manager` selects the OS-specific installer and exporter.
Package lists live under `install/hosts/<OS>/packages/` as
`<hostname>-pre.list`, `<hostname>-post.list`, and `<hostname>-foreign.list`.
An empty list is skipped; a missing list is an error.

Pre-setup installs the pre-list; the full setup offers the post and foreign
lists. To install a list directly or export installed packages:

```sh
~/repos/dotfiles/install/hosts/scripts/install-packages.sh --pre
~/repos/dotfiles/install/hosts/scripts/install-packages.sh --post
~/repos/dotfiles/install/hosts/scripts/install-packages.sh --foreign
~/.scripts/export-packages.sh
```

With no option, installation uses the post-list. Export replaces the post and
foreign lists with explicitly installed packages, not the pre-list; review the
resulting Git diff. The export shortcut is available after stowing `common`;
before that, run `config/common/.scripts/export-packages.sh` from the repo.
On Artix, foreign packages must be installed manually; the installer reports
their list rather than running `pacman -S`. On FreeBSD the foreign list is
passed to `pkg`.

## Pre-install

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

### TTY

```bash
loadkeys sv-latin1  # sv + -> us -
TERM=linux-m        # monochrome
setfont /usr/share/kbd/consolefonts/solar24x32.psfu.gz # larger font
setfont -R          # reset
```

List installed terminfo: `toe [-a]`
