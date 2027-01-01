#!/bin/bash
# Builds the test site and runs its checks: check2.js, check-spheres.js and check-home.js, at the same time.
# Prints why Childhood or Villagers is not shown, where it is not (tools/build.py, sphere_fault), and the contracts whose text changed since the last run here.
# CHILDREN_REPO is a clone of EShapiro2/Children, beside this repository's by default; it is brought up to date here.
# Read the output; push Website-site only after it ends with "all passed", and in a separate command.
cd "$(dirname "$0")/.." || exit 1
port=8765 old=/tmp/site-texts new=/tmp/site-texts.new bad=0
export NODE_PATH=$(npm root -g) CHILDREN_REPO=${CHILDREN_REPO:-$(cd ../../.. && pwd)/children}
git -C "$CHILDREN_REPO" pull -q --ff-only || echo "the clone of EShapiro2/Children was not brought up to date"
CERTIFY=0 SITE_TEST=1 python3 -I tools/build.py > /tmp/build.log 2>&1 || { tail -20 /tmp/build.log; echo "the build failed"; exit 1; }
grep -E '^(childhood|villagers): ' /tmp/build.log
python3 -m http.server $port --directory build/www > /dev/null 2>&1 & server=$!
trap 'kill $server' EXIT
sleep 1
declare -A pid
for c in check2 check-spheres check-home; do
  timeout 110 node docs/$c.js http://localhost:$port > /tmp/$c.log 2>&1 & pid[$c]=$!
done
for c in "${!pid[@]}"; do
  wait ${pid[$c]}; code=$?
  echo "## $c, exit $code"; cut -c1-160 /tmp/$c.log
  [ $code = 0 ] && ! grep -qE '^errors [1-9]' /tmp/$c.log || bad=1
done
# Each contract of the spheres by the hash of what its page shows, so that a changed text prints.
python3 -I - > $new <<'PY' || bad=1
import hashlib, json, os, re, sys
wrong = []
for s in ('abstract', 'digital', 'childhood', 'villagers'):
    w = os.path.join('build/www', s)
    if not os.path.isdir(w):
        continue
    t = open(os.path.join(w, 'data.js'), encoding='utf-8').read()
    for c in json.JSONDecoder().raw_decode(t[t.index('{'):])[0]['contracts']:
        d = open(os.path.join(w, 'detail', c['id'] + '.json'), encoding='utf-8').read()
        print('text', s + '/' + c['id'], hashlib.sha256((json.dumps(c, sort_keys=True) + d).encode()).hexdigest()[:10])
        # A contract of Childhood has the icon and the family of the Look line of its own text.
        p = os.path.join(os.environ['CHILDREN_REPO'], 'contracts', c['id'], 'contract.txt')
        m = s == 'childhood' and os.path.exists(p) and re.search(r'^Look:\s*(.+?),\s*([\w-]+)\s*$', open(p, encoding='utf-8').read(), re.M)
        if m and (c['icon'], c['family']) != m.groups():
            wrong.append(c['id'])
if wrong:
    print('childhood: the Look line is not shown:', ', '.join(wrong), file=sys.stderr)
    sys.exit(1)
PY
[ ! -f $old ] || { diff $old $new && echo "texts: no change"; }
mv $new $old
[ $bad = 0 ] && echo "all passed" || { echo "a check failed"; exit 1; }
