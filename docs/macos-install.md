# macOS setup

The `mac02.conf` file selects this host's Stow packages and `brew` manager.
Package install/export uses the shared dispatch; the rest of macOS setup
remains manual.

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

Link the Mac profile to install `~/.scripts/export-packages.sh`:

```sh
./install/hosts/scripts/link_config.sh install/hosts/macOS/mac02.conf
```

The Mac host profile selects `brew`, so the shared exporter dispatches to the
Homebrew helper. Export installed packages with:

```sh
~/.scripts/export-packages.sh
```

Export replaces the tracked `Brewfile`; review its diff before committing.
Install the Brewfile through the shared package installer:

```sh
./config/common/.scripts/install-packages.sh --post
```

Homebrew uses one Brewfile, so `--pre` and `--foreign` do not apply.
