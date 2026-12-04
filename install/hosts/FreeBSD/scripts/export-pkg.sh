#!/bin/sh
# FreeBSD

set -e

[ "$#" -eq 2 ] || { echo "Usage: $0 <output-directory> <hostname>" >&2; exit 1; }
OUTPUT_DIR=$1
HOSTNAME=$2

workdir=$(mktemp -d "$OUTPUT_DIR/.package-export.XXXXXX")
cleanup() {
    rm -f "$workdir/query" "$workdir/post" "$workdir/foreign"
    rmdir "$workdir"
}
trap cleanup 0
trap 'exit 1' HUP INT TERM

pkg query -e '%a = 0' '%R %o' > "$workdir/query"
awk '$1 == "FreeBSD-ports" {print $2}' "$workdir/query" > "$workdir/post"
awk '$1 != "FreeBSD-ports" && $1 != "FreeBSD-base" {print $2}' "$workdir/query" > "$workdir/foreign"
mv -f "$workdir/post" "$OUTPUT_DIR/$HOSTNAME-post.list"
mv -f "$workdir/foreign" "$OUTPUT_DIR/$HOSTNAME-foreign.list"
echo "Exported package lists to $OUTPUT_DIR"
