# dotfiles

Minimal window manager

Workstation setup for Linux, BSD, and macOS — dotfiles, installation guides, and build scripts

Copilot instructions for models and humans: [.github/copilot-instructions.md](.github/copilot-instructions.md)
Open work index: [TODO.md](TODO.md)
Documentation: [guides and reference](#documentation)

- Menus and monitoring handled by dmenu and simple shell scripts
- [Build](install/build) scripts included for source-built components:
`dwm`, `ghc`, `neovim`, `st`, `xkb`, `xmonad`
- Shared host-profile package dispatch; Linux, OpenBSD and FreeBSD use per-phase
lists, while macOS selects `brew` and uses Homebrew's native `Brewfile`.
- Distro-specific via `stow` packages — differences (init system, network backend)
are handled by swapping stow packages in
[host profiles](install/hosts/)

## Stack

| Component         | Choice          |
|-------------------|-----------------|
| Display server    | X11             |
| Window manager    | Xmonad          |
| Menus             | dmenu           |
| Editor / IDE      | Neovim          |
| Terminal          | st              |
| File manager      | lf              |
| Dotfile linking   | stow            |
| Keymaps           | setxkbmap/XKB   |

FreeBSD is kept as a backup and shares everything except Xmonad, using dwm
instead.

All things X11 — session startup, TTY recovery, debugging, component links:
[docs/x11.md](docs/x11.md)

## Configuration

Edit a trusted host profile at `install/hosts/<OS>/<hostname>.conf` to choose
Stow packages and a package manager. Linux, OpenBSD and FreeBSD profiles use
system package lists in `install/hosts/<OS>/packages/`; macOS selects `brew` and
uses its [Homebrew `Brewfile`](install/hosts/Darwin/Brewfile).

NB: Not everything in `config/` is stowed; some files are used directly.

---

## TL;DR

0. **Get and install a base system** of your choice 

|        | Artix         | FreeBSD   | OpenBSD |
|--------|---------------|-----------|---------|
| .iso   | [artix-base-openrc](https://artixlinux.org/download.php)|[FreeBSD](https://freebsd.org/where)|[OpenBSD](https://www.openbsd.org/faq/faq4.html)|
|My guide| [artixinstall](docs/artix-install.md)|[bsdinstall](docs/freebsd-install.md)|[OpenBSD](docs/openbsd-install.md)|

1. **Prepare by hand.** Set up git and your SSH key, clone the repository to
   `~/repos/dotfiles`, and build `st`. Artix and OpenBSD also need the package
   lists and XMonad libraries (and Artix needs GHC). Each step is described in the post-install guides: [Artix](docs/artix-post-install.md) or
   [OpenBSD](docs/openbsd-install.md#post-install)

2. **Build and link the rest.** Run `startx`, then from `st`:

```sh
~/repos/dotfiles/install/configure-build-install-link.sh

dotfiles $ ./install/configure-build-install-link.sh
/home/holmen1/repos/dotfiles/install/hosts/Linux/besk.conf
Install package list? [y/N]
Install foreign packages? [y/N]
Link dotfiles? [y/N]
Build xmonad? [y/N]
Install xmonad? [y/N]
Build xkb keymap? [y/N]
Link menu and xkbtoggle? [y/N]
Enable services? [y/N]
Run tests? [Y/n]
Sanity check: besk (Linux)
[ok] /home/holmen1/repos/dotfiles/install/hosts/Linux/besk.conf
[ok] st
[ok] xmonad
[ok] startx Xorg .xinitrc
[ok] xbindkeys
[ok] dmenu-menu
[ok] iwd running
[ok] dbus running
[ok] elogind running
[ok] bash
[ok] nvim
[ok] lf
[ok] git
[ok] ssh

Passed: 14  Failed: 0  Warnings: 0
```

Failed steps warn and leave later prompts available; the script exits nonzero
if any step failed.

See the [documentation](#documentation) for host profiles,
build requirements, and package export.
---

## Documentation

### Installation

- [Artix installation](docs/artix-install.md)
- [Artix checklist](docs/checklists/artix-checklist.md)
- [Artix post-installation](docs/artix-post-install.md)
- [FreeBSD installation](docs/freebsd-install.md)
- [OpenBSD installation](docs/openbsd-install.md)
- [macOS setup](docs/macos-install.md)

### Guides and reference

- [Builds](docs/build.md)
- [Hardware](docs/hardware.md)
- [Neovim](docs/nvim.md)
- [Service management](docs/service-management.md)
- [Shell commands](docs/shell.md)
- [X11](docs/x11.md)

## Structure

```text
dotfiles/
├── .github/
│   └── copilot-instructions.md
├── config/                  # Dotfiles and scripts
│   ├── common/
│   ├── dmenu/
│   ├── x/                   # X session startup
│   └── ...
├── docs/                    # Guides and reference
├── install/
│   ├── build/               # Source-built components
│   ├── host-profile.sh      # Print a selected host path
│   ├── *.sh                 # Shared setup scripts
│   └── hosts/
│       ├── Darwin/          # macOS profile and Homebrew setup
│       ├── FreeBSD/         # FreeBSD profiles, lists and scripts
│       ├── Linux/           # Artix
│       │   ├── <hostname>.conf
│       │   ├── packages/
│       │   └── scripts/
│       └── OpenBSD/         # OpenBSD profiles, lists and scripts
├── README.md
└── TODO.md
```

The host profile selects `pacman`, `pkg`, or `brew`. OpenBSD's package helpers
use `pkg_add` and `pkg_info`. The shared installer and exporter in
`install/` dispatch to the OS-specific helpers. Linux, OpenBSD and
FreeBSD use staged package lists; macOS uses the native `Brewfile`.

## Project Scope

Minimal "desktop" across multiple operating systems. Designed for low-spec hardware (tested on 4 GB RAM).

**Supported systems:**
- Linux: Artix (old install guides for Arch and Debian in
[stale](https://github.com/holmen1/dotfiles/tree/stale) branch, with older extras like Hyprland and xmobar kept there for reference)
- BSD: OpenBSD, with FreeBSD as a simpler backup
- macOS: Some config (zsh, nvim, kitty)

Linux and BSD use Bash, which runs `startx` from `.bash_profile` on local consoles. mac02 on macOS uses Zsh and Kitty, without `startx` or the common scripts. See the [shell profile layout](docs/shell.md#shell-profile-layout).
