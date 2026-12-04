#!/bin/sh
# Artix Linux

set -e

[ "$#" -eq 2 ] || { echo "Usage: $0 <output-directory> <hostname>" >&2; exit 1; }
OUTPUT_DIR=$1
HOSTNAME=$2

workdir=$(mktemp -d "$OUTPUT_DIR/.package-export.XXXXXX")
cleanup() {
    rm -f "$workdir/post" "$workdir/foreign" "$workdir/pacman.err"
    rmdir "$workdir"
}
trap cleanup 0
trap 'exit 1' HUP INT TERM

query_pacman() {
    if pacman "$1" > "$2" 2> "$workdir/pacman.err"; then
        cat "$workdir/pacman.err" >&2
    else
        status=$?
        if [ "$status" -eq 1 ] && [ ! -s "$2" ] && [ ! -s "$workdir/pacman.err" ]; then
            return 0
        fi
        cat "$workdir/pacman.err" >&2
        echo "Error: pacman $1 failed" >&2
        return "$status"
    fi
}

query_pacman -Qqen "$workdir/post"
query_pacman -Qqem "$workdir/foreign"
mv -f "$workdir/post" "$OUTPUT_DIR/$HOSTNAME-post.list"
mv -f "$workdir/foreign" "$OUTPUT_DIR/$HOSTNAME-foreign.list"
echo "Exported package lists to $OUTPUT_DIR"

