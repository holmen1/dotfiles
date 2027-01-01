#!/bin/sh
# Artix Linux

set -e

[ "$#" -eq 2 ] || { echo "Usage: $0 <output-directory> <hostname>" >&2; exit 1; }
OUTPUT_DIR=$1
HOSTNAME=$2

pacman -Qqen > "${OUTPUT_DIR}/${HOSTNAME}-post.list"
#pacman -Qqem > "${OUTPUT_DIR}/${HOSTNAME}-foreign.list"

