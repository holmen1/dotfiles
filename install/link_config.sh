#!/bin/sh

if [ -z "$1" ]; then
  echo "Usage: $0 <config-file>"
  exit 1
fi

CONFIG_FILE="$1"
STOW_DIR="$HOME/repos/dotfiles/config"
TARGET="$HOME"

if [ -f "$CONFIG_FILE" ]; then
  . "$CONFIG_FILE"
else
  echo "Error: Config file '$CONFIG_FILE' not found!"
  exit 1
fi
if [ -z "$packages" ]; then
  echo "Error: No packages defined in config file!"
  exit 1
fi

for package in $packages; do
  if [ ! -d "$STOW_DIR/$package" ]; then
    echo "Error: Stow package '$package' not found in '$STOW_DIR'." >&2
    exit 1
  fi
done

mkdir -p "$TARGET/.scripts" || exit 1 # Keep ~/.scripts a real directory, not a stow-folded symlink into the repo: several packages stow here, and with one package Stow folds it into a symlink so hand-made files land in the repo.

echo "Using config file: $CONFIG_FILE"
echo ""
failed=0
for package in $packages; do
    # Dry run to find intended link targets, --adopt needed here to prevent escape
    if ! dry=$(stow -n -v -R --adopt --ignore='.*\.md' -d "$STOW_DIR" -t "$TARGET" "$package" 2>&1); then
        printf '%s\n' "$dry" >&2
        echo "Error: stow dry run failed for '$package'." >&2
        exit 1
    fi
    # Back up any real files that would conflict
    if ! printf '%s\n' "$dry" | awk '/^LINK:/{print $2}' | while read -r target; do
        full="$HOME/$target"
        if [ -f "$full" ] && [ ! -L "$full" ]; then
            backup="$full.bak"
            if [ -e "$backup" ] || [ -L "$backup" ]; then
                stamp=$(date +%Y%m%d_%H%M%S) || exit 1
                backup="$full.bak.$stamp"
                n=1
                while [ -e "$backup" ] || [ -L "$backup" ]; do
                    backup="$full.bak.$stamp.$n"
                    n=$((n + 1))
                done
            fi
            mv "$full" "$backup" || exit 1
            echo "$package: backed up $target"
        fi
    done; then
        echo "Error: could not back up conflicts for '$package'." >&2
        failed=1
        continue
    fi
    # Restow
    if ! stow -R -v --ignore='.*\.md' -d "$STOW_DIR" -t "$TARGET" "$package" 2>&1; then
        failed=1
    fi
    #echo "$package: Stowed"
done

if [ "$failed" -ne 0 ]; then
    echo "Error: one or more packages could not be linked." >&2
    exit 1
fi
echo "Done."
