#!/bin/bash
# record.sh --- prints the cascade record of Mesh Feeds that the simulators read, into records/Mesh-Feeds beside this
# file (git ignores records/): runs ../cascade-drafts.sh on mesh_feeds, which compiles programs/gff/Mesh-Feeds.glp.
# The simulators read the record's full-schemas.txt and Mesh-Feeds.glp; GFF_RECORD or --record names another.
# Run from anywhere: bash programs/gff/sim/record.sh
set -eu
HERE="$(cd "$(dirname "$0")" && pwd)"
[ -f "$HERE/../cascade-drafts.sh" ] || { echo "record.sh: programs/gff/cascade-drafts.sh not found (it comes with Mesh Feeds)" >&2; exit 2; }
bash "$HERE/../cascade-drafts.sh" "$HERE/records" mesh_feeds
echo "record.sh: $HERE/records/Mesh-Feeds printed"
