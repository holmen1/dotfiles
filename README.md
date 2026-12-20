# dotfiles

Minimal window manager

Workstation setup for Linux, BSD, and macOS — dotfiles, installation guides, and build scripts

Copilot instructions for models and humans: [.github/copilot-instructions.md](.github/copilot-instructions.md)
Open work index: [TODO.md](TODO.md)
Structured docs index: [docs/README.md](docs/README.md)

- Menus and monitoring handled by dmenu and simple shell scripts
- [Build](install/build) scripts included for source-built components:
`dwm`, `ghc`, `neovim`, `st`, `xkb`, `xmonad`, `xlibre`
- Shared host-profile package dispatch; Linux and FreeBSD use per-phase lists,
while macOS selects `brew` and uses Homebrew's native `Brewfile`. Full setup is
automated for Artix and FreeBSD; macOS configuration remains manual.
- Distro-specific via `stow` packages — differences (init system, network backend)
are handled by swapping stow packages in
[host profiles](install/hosts/)

## Stack

|                   | Artix         | FreeBSD   |                       
|-------------------|---------------|-----------
| Display server    | Xorg / XLibre (X11) | Xorg / XLibre (X11) |
| Window manager    | Xmonad        | dwm       |
| Menus             | dmenu         | dmenu     |
| Editor / IDE      | Neovim        | Neovim    |
| Terminal          | st            | st        |
| File manager      | lf            | lf        |
| Dotfile linking   | stow          | stow      |
| Keymaps           | setxkbmap/XKB | setxkbmap/XKB|

All things X11 — session startup, TTY recovery, debugging, component links:
[docs/x11.md](docs/x11.md)

## Configuration

Edit a trusted host profile at `install/hosts/<OS>/<hostname>.conf` to choose
Stow packages and a package manager. Linux and FreeBSD profiles use system
package lists in `install/hosts/<OS>/packages/`; macOS selects `brew` and uses
its [Homebrew `Brewfile`](install/hosts/macOS/Brewfile).

---

## TL;DR

0. **Get and install a base system** of your choice 

|        | Artix         | FreeBSD   | OpenBSD |
|--------|---------------|-----------|---------|
| .iso   | [artix-base-openrc](https://artixlinux.org/download.php)|[FreeBSD](https://freebsd.org/where)|[OpenBSD](https://www.openbsd.org/faq/faq4.html)|
|My guide| [artixinstall](docs/artix-install.md)|[bsdinstall](docs/bsd-install.md)|[OpenBSD](docs/openbsd-install.md)|

1. **Clone the repository over HTTPS and run pre-setup from the TTY.** Add
   the generated SSH key to GitHub before the pre-setup's final check.

```sh
mkdir -p ~/repos
git clone https://github.com/holmen1/dotfiles.git ~/repos/dotfiles
~/repos/dotfiles/install/hosts/scripts/pre-configure-build-install-link.sh
```

2. **Switch the remote to SSH, then continue setup.** Pre-setup offers a
   temporary xterm session for an optional X test. Full setup links the session
   configuration and builds the window manager.

```sh
git -C ~/repos/dotfiles remote set-url origin git@github.com:holmen1/dotfiles.git
git -C ~/repos/dotfiles ls-remote origin HEAD
~/repos/dotfiles/install/hosts/scripts/configure-build-install-link.sh
```

See the [documentation](docs/INDEX.md) for host profiles,
build requirements, and package export.
---

## Structure

```text
dotfiles/
├── .github/
│   └── copilot-instructions.md
├── .gitignore
├── config/                  # Stow packages
│   ├── artixinstall
│   ├── artixinstall-besk
│   ├── bash
│   ├── brave
│   ├── bsdinstall
│   ├── colors
│   ├── common/              # Shared configuration and commands
│   │   └── .scripts/
│   ├── dunst
│   ├── gdb
│   ├── kitty
│   ├── ksh
│   ├── lf
│   ├── librewolf
│   ├── macinstall
│   ├── nvim
│   ├── vscode
│   ├── wallpapers
│   ├── xkb
│   ├── xmonad
│   └── zsh
├── docs/
│   ├── README.md            # Documentation index
│   ├── archive/
│   ├── artix-checklist.md
│   ├── artix-install-simple.md
│   ├── artix-install.md
│   ├── artix-post-install.md
│   ├── bsd-install.md
│   ├── build.md
│   ├── guides/
│   ├── hardware.md
│   ├── service-management.md
│   ├── shell.md
│   ├── vim-quickref.md
│   └── x11.md
├── install/
│   ├── build/               # Source-built components
│   │   ├── README.md
│   │   ├── dwm
│   │   ├── ghc
│   │   ├── neovim
│   │   ├── st
│   │   ├── xkb
│   │   ├── xlibre
│   │   └── xmonad
│   └── hosts/
│       ├── FreeBSD/         # FreeBSD profiles, lists and scripts
│       ├── Linux/           # Artix profiles, lists and scripts
│       ├── OpenBSD/         # potato scaffold only; not supported yet
│       ├── macOS/           # Manual Homebrew setup
│       └── scripts/         # Shared host setup
├── README.md
└── TODO.md
```

Each Artix or FreeBSD host follows this layout:

```text
install/hosts/
├── scripts/                              # Shared by supported hosts
│   ├── host-profile.sh                   # Select and load the profile
│   ├── pre-configure-build-install-link.sh
│   ├── configure-build-install-link.sh
│   ├── link_config.sh                    # Stow the selected packages
│   ├── install-packages.sh
│   ├── export-packages.sh
│   ├── sanity-check.sh
│   └── ...
└── <OS>/                                 # Linux or FreeBSD
    ├── <hostname>.conf                   # Host settings and Stow packages
    ├── packages/
    │   ├── <hostname>-pre.list           # Pre-setup packages
    │   ├── <hostname>-post.list          # Full setup packages
    │   └── <hostname>-foreign.list       # Foreign packages
    └── scripts/                          # Shared by hosts on this OS
        ├── install-<package_manager>.sh
        ├── export-<package_manager>.sh
        ├── enable-service.sh
        ├── monitor-battery.sh
        └── monitor-wifi.sh
```

The host profile selects `pacman`, `pkg`, or `brew`. OpenBSD's package helpers
use `pkg_add` and `pkg_info`; the `potato` host remains a scaffold and is not
a supported setup target. The shared installer and exporter in
`install/hosts/scripts/` dispatch to the OS-specific helpers. Linux and
FreeBSD use staged package lists; macOS uses the native `Brewfile`.

## Project Scope

Minimal "desktop" across multiple operating systems. Designed for low-spec hardware (tested on 4 GB RAM).

**Supported systems:**
- Linux: Artix (old install guides for Arch and Debian in
[stale](https://github.com/holmen1/dotfiles/tree/stale) branch, with older extras like Hyprland and xmobar kept there for reference)
- BSD: FreeBSD
- OpenBSD: `potato` scaffold only; not supported yet
- macOS: Some config (zsh, nvim, kitty)
