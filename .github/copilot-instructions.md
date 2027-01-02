# Copilot instructions

## Repository map

- `config/` holds user configuration organized by tool/component; host profiles select Stow packages, while some scripts are used directly from the repo.
- `install/` holds shared setup scripts; `install/hosts/` holds OS- and hostname-specific configuration and per-OS scripts. `install/hosts/Darwin/mac02.conf` selects the Mac Stow packages and `brew` package manager.
- `install/build/` holds build scripts for source-compiled components (xmonad, dwm, st, xkb, neovim, ghc, xlibre).
- `docs/` holds structured long-form documentation (indexed in `README.md`).
- The stack is X11-centric. Artix and OpenBSD use **xmonad**; FreeBSD is a simpler backup using **dwm**, without GHC. All use `st` and `xkb`; X server choice is host-specific.

### Reference implementations

Artix, OpenBSD and FreeBSD are set up with manual steps using the sub-scripts; macOS uses the shared package install/export dispatch with Homebrew but keeps the remaining setup manual. (Old archinstall/debianinstall guides and extras like Hyprland/xmobar live on the `stale` branch.)

## Build and install commands

### Host setup

- **Artix, OpenBSD and FreeBSD:** Follow the OS guide (`docs/artix-post-install.md`, `docs/openbsd-install.md`, `docs/freebsd-install.md`): `sanity-check.sh` (host profile and GitHub SSH key), `install-packages.sh`, component builds, `link_config.sh`, `link-system-commands.sh`, then `sanity-check.sh` again. The sub-scripts live in `install/`.
- `./install/configure-build-install-link.sh` optionally runs the later steps with prompts.
- **macOS packages:** Use `./install/install-packages.sh --post`; it dispatches to Homebrew's `Brewfile`. Export with `./install/export-packages.sh`. The rest of Mac setup remains manual.

### Component builds

- Build XMonad libs (Haskell dependencies): `./install/build/xmonad/build-xmonad-libs.sh`
- Build custom XMonad binary: `./install/build/xmonad/build-xmonad.sh`
- Install custom XMonad: `./install/build/xmonad/install-xmonad.sh`
- Build dwm: `./install/build/dwm/build-dwm.sh`
- Install dwm: `./install/build/dwm/install-dwm.sh`
- Build st (Simple Terminal): `./install/build/st/build-st.sh`
- Install st (Simple Terminal): `./install/build/st/install-st.sh`
- Build XKB keymap (with an active X display): `./install/build/xkb/build-xkb.sh <layout>` (e.g. `us` or `se`)
- Build Neovim from source: `./install/build/neovim/build-neovim.sh`
- Install GHC from an x86_64 Debian 12 binary distribution: `./install/build/ghc/build-ghc.sh <version>` (e.g. `9.12.2`); installs to `/usr/local`
- Install XLibre: use the repo packages (`xlibre-xserver`, `xlibre-input-libinput`; on Artix via `pacman`)

## Test and verification commands

- **General sanity check:** `./install/sanity-check.sh`
- **XLibre smoke test:** `./install/build/xlibre/test.sh`
- **XMonad build chain:** `build-xmonad-libs.sh` (deps), then `build-xmonad.sh` (binary), then `install-xmonad.sh` (deploy) — all three are required; `xmonad --recompile && xmonad --restart` alone does **not** deploy a new binary on this machine (see Architecture below).

## Architecture

- **Reproducible multi-OS setup:** Artix, OpenBSD and FreeBSD share the host scripts; macOS is handled separately.
- **Hostname-based profiles:** `install/hosts/<OS>/<hostname>.conf` defines host settings, package manager, Stow packages and components. Linux profiles additionally identify the distribution. Linux, OpenBSD and FreeBSD package lists are separate `.list` files; macOS uses a Homebrew `Brewfile`.
- **Central link configuration:** The host profile's `packages` variable selects stow packages from `config/`. The linker (`install/link_config.sh`) backs up conflicting real files as `*.bak`.
- **Standalone build factories:** Source-built components in `install/build/` are self-contained. XMonad binaries are staged to `install/build/xmonad/bin/`, then installed to `/opt/xmonad/` and symlinked at `/usr/local/bin/xmonad`. GHC is installed directly to `/usr/local`.
- **XMonad build chain:** `build-xmonad-libs.sh` uses Cabal only to install pinned `xmonad`/`xmonad-contrib` libraries into the shared Cabal store (rerun only when bumping versions). `build-xmonad.sh` then compiles/links `xmonad.hs` directly with plain GHC — no per-project cabal file. Details: `install/build/xmonad/README.md`; history: `install/build/xmonad/LESSONS_LEARNED.md`.
- **XMonad deployment:** `build-xmonad.sh` writes a fresh binary under `install/build/xmonad/bin/`; run `install-xmonad.sh` to deploy it.
- **Centralized color scheme:** `config/colors/shell-colors.sh` holds shell colors and the terminal foreground setting; Bash and Zsh source it directly from the repository without stowing it. dmenu scripts and `lf` consume those exports. See `config/colors/README.md`.
- **Shell profile layout:** Bash is the Linux/BSD shell: `.bash_profile` loads `.bashrc` and starts X on local consoles. Zsh is the macOS shell for mac02 and uses only `.zshrc`, without `startx` or common scripts. Both interactive files are self-contained and use the same section order; see `docs/shell.md`. `config/ksh/` is a manual root profile and must not be stowed.
- **X11 session setup:** `config/x/.xinitrc` reads the active host profile for the window manager, terminal, and layout; `xkb-toggle` applies the custom keymap. All X11 session/TTY/debugging topics are collected in `docs/x11.md`.

## Conventions

- **No slop:** Keep code and documentation minimal and accurate; avoid filler and unnecessary workarounds.
- **Minimal changes:** If a one-line change solves the request, use it. Preserve existing names and structure; do not bundle unrelated cleanup. Prefer straightforward scripts and assume the configured environment is correct. Avoid speculative checks, recovery logic, temporary files, and abstractions unless requested or needed for a demonstrated problem. Report failures clearly, and warn the user of specific risks when leaving out relevant checks; recoverable risks such as overwriting version-controlled package lists may be acceptable.
- **Shell dialect:** Scripts are POSIX `sh` unless explicitly marked otherwise (e.g., `#!/bin/bash`). Avoid bashisms in shared scripts.
- **Privilege escalation:** `sudo` on Artix and FreeBSD, `doas` on OpenBSD.
- **Hardcoded path:** Many scripts assume the repo lives at `~/repos/dotfiles`. When editing commands or docs, keep this path in sync. If refactoring to use a different path, update all installer scripts and tests.
- **Version naming in binaries:** Compiled xmonad binaries go to `/opt/xmonad/xmonad-X.Y.Z-YYYYMMDD_HHMMSS` (release-candidate marker stripped, build timestamp kept) and are symlinked via `/usr/local/bin/xmonad` (no version in symlink). This allows parallel versions and easy rollback.
- **XKB OS variants:** The keymap is built by `build-xkb.sh` into `~/.cache/custom-keymap.xkb`. Toggle is handled by `xkb-toggle.sh` (linked to `/usr/local/bin/xkb-toggle`).
- **Distro-specific dotfiles:** If a tool differs between distros, use separate stow packages (e.g., `config/artixkeys/` and `config/freebsdkeys/`). The host profile selects which package to stow.
- **Stow package organization:** The host profile selects directories under `config/` to stow (e.g., `config/nvim/`, `config/bash/`). Some directories, such as `config/dmenu/`, contain scripts used directly from the repo.
- **Link config format:** The host profile is a shell snippet sourced by the linker; it sets a `packages` variable as a space-separated list of stow package names (e.g. `packages="bash nvim common artixkeys lf x"`). The linker stows each named directory from `config/` into `$HOME`.
- **Debugging:** When diagnosing issues, inspect the actual files and logs rather than guessing. Use sanity check scripts to verify setup state. `.xinitrc` logs missing essential programs to `~/.xinitrc-errors.log`; an invalid host profile stops startup.

## Common workflows

### Adding a new distro or computer profile

1. Copy an existing `install/hosts/<OS>/<hostname>.conf` and set the components and stow packages. Create the host's separate pre, post and foreign package lists under `install/hosts/<OS>/packages/`.
2. Follow the manual setup steps in the OS guide on the host, ending with `install/sanity-check.sh`. A new OS or Linux distribution also requires explicit support in the general scripts.

### Modifying or adding a dotfile

1. Add or edit files under `config/<tool>/` (e.g., `config/nvim/.config/nvim/init.lua`).
2. Ensure the directory is listed in the appropriate host profile for systems that should use it.
3. If the change is tool-specific, edit only that stow package.
4. If distro-specific, create or modify the distro-specific package (e.g., `config/artixkeys/` vs `config/freebsdkeys/`).
5. Re-link if the repo is already installed: `bash install/link_config.sh <profile_links_config>`.

### Documentation

- `README.md` is the documentation index — register any new doc there.
- Durable, repeatable knowledge belongs in `docs/` topic guides: `x11.md` (session/TTY/debugging/input), `artix-install.md`, `artix-post-install.md`, `freebsd-install.md`, `openbsd-install.md`, `macos-install.md`, `hardware.md`, `build.md`, `shell.md` (reusable one-liners and the `.bashrc` shortcut index), and `nvim.md`.
- `LESSONS_LEARNED.md` files keep incident history and forensics; extract durable rules into `docs/` and cross-link.
- Keep general installation READMEs concise and link into `docs/`; retain the main README and component documentation in `config/` and `install/build/`.
- After doc moves/renames, verify all relative markdown links still resolve.

### Building a component locally for testing

1. Run the build script, e.g., `./install/build/xmonad/build-xmonad-libs.sh` then `build-xmonad.sh`.
2. The binary lands in `install/build/xmonad/bin/`.
3. Install with `install-xmonad.sh` which copies to `/opt/xmonad/` and symlinks `/usr/local/bin/xmonad`.
4. For dwm (FreeBSD): `./install/build/dwm/build-dwm.sh` then `install-dwm.sh`.
