# dotfiles

Minimal window manager

Workstation setup for Linux, BSD, and macOS — dotfiles, installation guides, and build scripts

Copilot instructions for models and humans: [.github/copilot-instructions.md](.github/copilot-instructions.md)
Open work index: [TODO.md](TODO.md)
Structured docs index: [docs/INDEX.md](docs/INDEX.md)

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
```

See the [documentation](docs/INDEX.md) for host profiles,
build requirements, and package export.
---

## Structure

```text
dotfiles/
├── .github/
│   └── copilot-instructions.md
├── .gitignore
├── config/                  # Dotfiles and scripts
│   ├── artixkeys
│   ├── bash
│   ├── browsers             # Bookmarks
│   ├── freebsdkeys
│   ├── colors
│   ├── common/              # Shared configuration and commands
│   │   └── .scripts/
│   ├── dmenu                # Menu scripts used directly from the repo
│   ├── gdb
│   ├── kitty
│   ├── ksh
│   ├── lf
│   ├── macbookkeys
│   ├── nvim
│   ├── vscode
│   ├── wallpapers
│   ├── x                    # X session startup
│   ├── xkb
│   ├── xmonad
│   └── zsh
├── docs/
│   ├── INDEX.md             # Documentation index
│   ├── checklists/
│   ├── artix-install.md
│   ├── artix-post-install.md
│   ├── build.md
│   ├── freebsd-install.md
│   ├── hardware.md
│   ├── macos-install.md
│   ├── nvim.md
│   ├── openbsd-install.md
│   ├── service-management.md
│   ├── shell.md
│   └── x11.md
├── install/
│   ├── build/               # Source-built components
│   │   ├── README.md
│   │   ├── dwm
│   │   ├── ghc
│   │   ├── neovim
│   │   ├── st
│   │   ├── xkb
│   │   ├── xlibre
│   │   └── xmonad
│   ├── *.sh                 # Shared host setup
│   └── hosts/
│       ├── Darwin/          # macOS profile and Homebrew setup
│       ├── FreeBSD/         # FreeBSD profiles, lists and scripts
│       ├── Linux/           # Artix profiles, lists and scripts
│       └── OpenBSD/         # OpenBSD profiles, lists and scripts
├── README.md
└── TODO.md
```

Host setup follows this layout (not every OS has every file):

```text
install/
├── host-profile.sh                       # Print a selected host path
├── sanity-pre-check.sh
├── configure-build-install-link.sh
├── install-packages.sh
├── export-packages.sh
├── enable-services.sh
├── link_config.sh
├── link-system-commands.sh
├── sanity-check.sh
└── hosts/
    └── <OS>/                             # Darwin, Linux, OpenBSD or FreeBSD
        ├── <hostname>.conf               # Host settings and Stow packages
        ├── Brewfile                      # Darwin packages
        ├── packages/                     # Non-Darwin package lists
        │   ├── <hostname>-pre.list
        │   ├── <hostname>-post.list
        │   └── <hostname>-foreign.list
        └── scripts/                      # Helpers for this OS
            ├── install-<package_manager>.sh
            ├── export-<package_manager>.sh
            ├── enable-service.sh
            ├── monitor-battery.sh
            └── monitor-wifi.sh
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
