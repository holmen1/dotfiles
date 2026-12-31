#!/bin/sh
#
# Compile and link the custom xmonad binary using plain GHC, against the
# libraries/environment file installed by build-xmonad-libs.sh.
#
# No cabal project is needed here, neither .ghc.environment.*,
# since explicit library links gcc-style

set -e

XMONAD_VER="0.18.1"
XMONAD_CONTRIB_VER="0.18.2"

ENV_DIR=~/repos/dotfiles/config/xmonad/.config/xmonad
BUILD_DIR=~/repos/dotfiles/install/build/xmonad
BIN_DIR="$BUILD_DIR/bin"

if [ ! -f "$ENV_DIR/xmonad.hs" ]; then
    echo "Error: $ENV_DIR/xmonad.hs not found" >&2
    exit 1
fi
if command -v ghc >/dev/null 2>&1; then
    GHC_VER="$(ghc --numeric-version)"
    echo "Using ghc-$GHC_VER"
else
    echo "Error: no ghc found on PATH"
    exit 1
fi

RELEASE_CANDIDATE=$BIN_DIR/xmonad-$XMONAD_VER-ghc-$GHC_VER-rc-"$(date +%Y%m%d_%H%M%S)"
mkdir -p "$BIN_DIR"

echo ""
echo "=== Compiling custom xmonad binary ==="
ghc --make "$ENV_DIR/xmonad.hs" \
    -Wall \
    -package "xmonad-$XMONAD_VER" \
    -package "xmonad-contrib-$XMONAD_CONTRIB_VER" \
    -fforce-recomp \
    -outputdir "$BIN_DIR" \
    -o "$RELEASE_CANDIDATE"

echo ""
echo "Binary: $RELEASE_CANDIDATE"

# Health check
if "$RELEASE_CANDIDATE" --version 2>/dev/null | grep -q "xmonad"; then
    echo "Health check: OK ($("$RELEASE_CANDIDATE" --version))"
else
    echo "Health check: FAIL — binary did not respond to --version"
fi
