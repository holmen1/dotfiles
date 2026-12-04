#!/bin/sh
# FreeBSD

set -e

[ "$#" -eq 2 ] || { echo "Usage: $0 <output-directory> <hostname>" >&2; exit 1; }
OUTPUT_DIR=$1
HOSTNAME=$2

# Export manually installed packages
pkg query -e '%a = 0' '%R %o' | awk '$1 == "FreeBSD-ports" {print $2}' > "${OUTPUT_DIR}/${HOSTNAME}-post.pkg"
echo "Exported list of explicitly installed packages to ${OUTPUT_DIR}/${HOSTNAME}-post.pkg"

# Export packages built from ports
pkg query -e '%a = 0' '%R %o' | awk '$1 != "FreeBSD-ports" && $1 != "FreeBSD-base"  {print $2}' > "${OUTPUT_DIR}/${HOSTNAME}-foreign.pkg"
echo "Exported list of ports to ${OUTPUT_DIR}/${HOSTNAME}-foreign.pkg"
