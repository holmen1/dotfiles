# macOS setup

The `mac02.conf` file selects this host's Stow packages and `brew` manager.
Package install/export uses the shared dispatch; the rest of macOS setup
remains manual.

mac02 uses Zsh (`config/zsh/.zshrc`) and Kitty. It does not use `startx` or the
common scripts. Linux and BSD use Bash, which starts X from
`config/bash/.bash_profile`. See the [shell profile layout](shell.md#shell-profile-layout).

## Basic Homebrew Commands

- **Install a package:**
  ```bash
  brew install <package-name>
  ```
- **Remove a package:**
  ```bash
  brew uninstall <package-name>
  ```

- **Update Homebrew itself:**
  ```bash
  brew update
  ```

- **Upgrade all packages:**
  ```bash
  brew upgrade
  ```

- **Upgrade a specific package:**
  ```bash
  brew upgrade <package-name>
  ```

- **Search for a package:**
  ```bash
  brew search <package-name>
  ```

- **List installed packages:**
  ```bash
  brew list
  ```

- **Check for outdated packages:**
  ```bash
  brew outdated
  ```


## Exporting and Installing Packages

The Mac host profile selects `brew`, so the shared exporter dispatches to the
Homebrew helper. Export installed packages with:

```sh
./install/export-packages.sh
```

Export replaces the tracked `Brewfile`; review its diff before committing.
Install the Brewfile through the shared package installer:

```sh
./install/install-packages.sh --post
```

Homebrew uses one Brewfile, so `--pre` and `--foreign` do not apply.
