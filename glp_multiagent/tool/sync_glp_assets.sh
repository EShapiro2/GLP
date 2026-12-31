#!/usr/bin/env bash
# Build the bundled GLP assets from the canonical sources in programs/.
# The bundle is what sandboxed platforms (iOS) load; the macOS app reads the
# repo directly. Run this before any iOS build so the on-device app runs the
# exact same program the macOS app and the headless tests do.
#
# The bundle holds every .glp of the trees the app loads --- the directories
# GlpPaths names (lib/glp_sources.dart) --- read from the repository as
# discovery reads a program: every .glp file of the program's directory tree,
# together with the self.glp of each directory from the root down to it (TGLP
# modules.tex, Compilation, first step), and a .vglp where no .glp stands
# beside it, with the dispatcher's generic source it is compiled with
# (program_linker.dart, _addVglpModules).  No file is named here, so none
# drifts from the tree.  Until 2026-10-07 this script and lib/glp_sources.dart
# each listed the files, and both lacked what the trees had gained since:
# social/graph/ui/self.glp (GSG, gap abe6081f), grassapp/budget/,
# social/graph/endapp/, cssn/village/ and the currencies' two programs.  The
# coins and sovereign source trees went with their one-heap hosts,
# main_coins.dart and main_sovereign.dart, on 2026-11-03 (GLP #11, Code_inbox
# 2026-11-03 18:03 UTC): the super-app installs those mini-apps as the
# artefacts built below.
#
# The tree is staged under assets/glp/programs/ as the engine reads it, and
# the certified mini-apps' artefacts are built into it.  Flutter bundles the
# files of a directory pubspec.yaml names and not those of its subdirectories,
# so the staged tree is then laid out flat under assets/glp/bundle/, one
# numbered file per staged file, and assets/glp/manifest.txt, generated with
# it, gives each its path in the tree --- the list iOS needs at build time,
# generated from the tree.  pubspec.yaml names those two and nothing else.
set -euo pipefail
cd "$(dirname "$0")/.."           # glp_multiagent/
SRC=../programs
# A test may stage elsewhere, by GLP_ASSETS_OUT.
OUT=${GLP_ASSETS_OUT:-assets/glp}
DST=$OUT/programs
# The trees the app loads: GlpPaths's directories, with the root self.glp.
TREES="social/graph cssn currencies/bonds"
# With --tester, the tester's build's bundle (lib/main_tester.dart;
# phones/tools/build.sh, mode tester): the tester's harness, Phones'
# programs/phones/harness, staged too.  The default bundle, the released
# app's and the one the suite stages, has none of it
# (test/glp_sources_platform_test.dart).
#
# With --sphere NAME, the bundle of a Grassroots Sphere App (lib/main_sphere.dart;
# phones/tools/build-sphere.sh): of programs/spheres/NAME its program compiled,
# NAME/app.program, sphere.txt, and the modules that the root self.glp exposes,
# since the runtime reads the scope of the root where it posts the first goal;
# and none of the Grassroots App's trees or certified mini-apps.
SPHERE=
case "${1:-}" in
  "") ;;
  --tester) TREES="$TREES phones/harness" ;;
  --sphere) SPHERE=${2:?the name of a sphere}; TREES=
    [ -f "$SRC/spheres/$SPHERE/app.program" ] || { echo "sync_glp_assets: no programs/spheres/$SPHERE/app.program; phones/tools/build-sphere.sh makes it" >&2; exit 1; } ;;
  *) echo "usage: sync_glp_assets.sh [--tester | --sphere NAME]" >&2; exit 2 ;;
esac
rm -rf "$OUT"
mkdir -p "$DST"

# Stage programs/<path> at the same path in the bundle's tree.
stage() {
  mkdir -p "$DST/$(dirname "$1")"
  cp "$SRC/$1" "$DST/$1"
}

stage self.glp
for t in $TREES; do
  # The self.glp of each directory between the root and the tree.
  d=$(dirname "$t")
  while [ "$d" != "." ]; do
    if [ -f "$SRC/$d/self.glp" ]; then stage "$d/self.glp"; fi
    d=$(dirname "$d")
  done
  # Every .glp of the tree, and every .vglp no hand-written .glp stands for.
  while read -r f; do
    case "$f" in
      *.vglp) if [ -f "$SRC/${f%.vglp}.glp" ]; then continue; fi ;;
    esac
    stage "$f"
  done < <(cd "$SRC" && find "$t" -type f \( -name '*.glp' -o -name '*.vglp' \) | sort)
done
# The services the Grassroots App is configured with, which its first act
# names (GSA paper, Appendix "The Operating System", "Boot", 1d430b6: "the
# configuration is a file of the repository the app reads when it is built"),
# beside the program; SuperAppHost reads it (readServices).
stage social/graph/core/services.json
if [ -n "$SPHERE" ]; then stage "spheres/$SPHERE/sphere.txt"; stage "spheres/$SPHERE/app.program"
  for m in $(sed -n 's/^-expose(\([a-z0-9_#]*\)).*/\1/p' "$SRC/self.glp" | tr '#' '/'); do
    stage "$m.glp"
    d=$(dirname "$m")
    while [ "$d" != "." ]; do
      if [ -f "$SRC/$d/self.glp" ]; then stage "$d/self.glp"; fi
      d=$(dirname "$d")
    done
  done
fi
if [ -z "$SPHERE" ]; then
# The drawing programs of the UI language (lib/ui_runtime/pictures.dart): GLP programs the device runs
# for a screen, each loading on its own.
for f in "$SRC"/gce/ui/pictures/*.glp; do
  [ -f "$f" ] && stage "${f#"$SRC"/}"
done
# The cards the mini-apps' screens are drawn by (lib/app_cards.dart): apps.json,
# which names each app's, and every card.
for f in "$SRC"/gce/ui/apps.json "$SRC"/gce/ui/*.ui.json; do
  stage "${f#"$SRC"/}"
done
fi
# The look of each app, read where the site's build reads it
# (lib/ui_runtime/look.dart; GSA #2, 2026-11-09): each family's colours,
# apps/look.json; each contract's NAME.txt, whose interface pragmas open with
# its Look line, 'Look: <icon>, <family>' (GSC's Section 2); and the site's
# about.json, which holds a contract's icon and family until its owner writes
# that line, staged beside programs/ at its place in the repository.
stage apps/look.json
while read -r f; do
  stage "${f#"$SRC"/}"
done < <(grep -rl --include='*.txt' '^% Owner:' "$SRC" | sort)
mkdir -p "$OUT/servers/peoplesweb/web"
cp ../servers/peoplesweb/web/about.json "$OUT/servers/peoplesweb/web/about.json"
# A .vglp is compiled with the dispatcher's generic source, programs/vglp/dispatcher.glp,
# and its part typed over the type of a position, programs/vglp/views.glp.
if [ -n "$(find "$DST" -name '*.vglp')" ]; then
  stage vglp/dispatcher.glp
  stage vglp/views.glp
fi

if [ -z "$SPHERE" ]; then
# The certified mini-apps the super-app installs reach the phone as artefacts,
# not as sources: the agent's load_file/2 resolves a name only within its own
# directory, and what it reads there is a certified compiled program. A .glpw
# is a build product (gitignored), so it is built here from the canonical
# sources rather than copied --- the same :artefact the tests use, writing
# <name>.glpw into the super-app's directory in the bundle.  The child-safe
# mini-app is not among them until GSG ports the super-app to CSSN's compiled
# platform (GLP #9 Cowork, Code_inbox 2026-10-20 09:22 UTC, item 1).
( cd ../glp_runtime && for prog in ../programs/social/graph/pingapp \
                                   ../programs/currencies/coins/currency \
                                   ../programs/currencies/sovereign/denominated \
                                   ../programs/currencies/bonds/dated \
                                   ../programs/apps/gsg \
                                   ../programs/apps/gsn; do
    printf ':artefact %s %s\n:quit\n' \
      "$prog" "../glp_multiagent/$DST/social/graph/core" | bin/glpc
  done ) | grep -E '(✓ Wrote|Artefact failed|Error:)' || true
fi

# The staged tree laid out flat, with its manifest (above): written before the
# artefacts are asserted, so that a missing one leaves the rest of the bundle.
mkdir -p "$OUT/bundle"
# The first line names the content of the bundle, a digest of its files and
# their paths: a phone that has copied it once copies it no more
# (lib/glp_sources.dart).
sum256() { if command -v sha256sum >/dev/null; then sha256sum; else shasum -a 256; fi | cut -d ' ' -f 1; }
printf '# %s\n' "$(cd "$OUT" && find programs servers -type f | sort | while read -r p; do printf '%s\n' "$p"; cat "$p"; done | sum256)" > "$OUT/manifest.txt"
n=0
while read -r p; do
  n=$((n + 1))
  name=$(printf '%04d' "$n")
  cp "$OUT/$p" "$OUT/bundle/$name"
  printf '%s\t%s\n' "$name" "$p" >> "$OUT/manifest.txt"
done < <(cd "$OUT" && find programs servers -type f | sort)

for a in pingapp currency denominated dated gsg gsn; do
  [ -n "$SPHERE" ] || test -s "$DST/social/graph/core/$a.glpw" \
    || { echo "sync_glp_assets: $a.glpw was not written" >&2; exit 1; }
done

# The build's name, which a debuggable build reports at each launch
# (lib/debuglog/device.dart; GLP/phones/docs/debugging.md, "The phone side",
# item 2): GLP's commit the bundle was built from, with "-dirty" where the
# working tree differs from it.
commit=$(git rev-parse HEAD 2>/dev/null || echo unknown)
if [ "$commit" != unknown ] && ! git diff --quiet HEAD -- 2>/dev/null; then
  commit="$commit-dirty"
fi
printf '%s\n' "$commit" > "$OUT/build.txt"

echo "Synced GLP assets from $SRC -> $OUT ($n files, build $commit)"
