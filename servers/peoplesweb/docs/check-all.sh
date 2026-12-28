#!/bin/bash
# Builds the test site and runs its checks: check2.js, check-spheres.js and check-spheres-features.js, at the same time.
# Prints the records of the contracts that changed since the last run here (records.js).
# Read the output; push Website-site only after it ends with "all passed", and in a separate command.
cd "$(dirname "$0")/.." || exit 1
port=8765 old=/tmp/site-records new=/tmp/site-records.new bad=0
export NODE_PATH=$(npm root -g)
CERTIFY=0 SITE_TEST=1 python3 -I tools/build.py > /tmp/build.log 2>&1 || { tail -20 /tmp/build.log; echo "the build failed"; exit 1; }
python3 -m http.server $port --directory build/www > /dev/null 2>&1 & server=$!
trap 'kill $server' EXIT
sleep 1
declare -A pid
for c in check2 check-spheres check-spheres-features; do
  timeout 110 node docs/$c.js http://localhost:$port > /tmp/$c.log 2>&1 & pid[$c]=$!
done
for c in "${!pid[@]}"; do
  wait ${pid[$c]}; code=$?
  echo "## $c, exit $code"; cut -c1-160 /tmp/$c.log
  [ $code = 0 ] && ! grep -qE '^errors [1-9]' /tmp/$c.log || bad=1
done
node docs/records.js http://localhost:$port > $new || bad=1
[ ! -f $old ] || { diff $old $new && echo "records: no change"; }
mv $new $old
[ $bad = 0 ] && echo "all passed" || { echo "a check failed"; exit 1; }
