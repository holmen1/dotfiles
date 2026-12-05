#!/bin/ksh
# OpenBSD

set -e

[ "$#" -eq 2 ] || { echo "Usage: $0 <output-directory> <hostname>" >&2; exit 1; }
OUTPUT_DIR=$1
HOSTNAME=$2

pkg_info -mz > "${OUTPUT_DIR}/${HOSTNAME}-post.list"
echo "Exported package lists to $OUTPUT_DIR"
