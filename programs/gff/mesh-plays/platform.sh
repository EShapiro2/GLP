#!/bin/bash
# platform.sh --- prints platform.vglp, the canonical CVA platform of the draft contract Mesh Feeds, which this directory
# loads: runs the cascade on Mesh Feeds (../cascade-drafts.sh, into a temporary directory) and copies the record's
# platform.vglp here.  The file is printed, not written, and is not committed (.gitignore); nothing new is compiled to a
# platform in the tree (CONTRIBUTING.md, "Contracts").  Run from anywhere: bash programs/gff/mesh-plays/platform.sh
set -eu
HERE="$(cd "$(dirname "$0")" && pwd)"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
bash "$HERE/../cascade-drafts.sh" "$TMP" mesh_feeds
cp "$TMP/Mesh-Feeds/platform.vglp" "$HERE/platform.vglp"
echo "platform.sh: $HERE/platform.vglp printed"
