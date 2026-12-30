#!/bin/bash
# the check of one contract by the Calculus's checker, three times each; it runs in a copy of the tree
rm -rf /root/perf/treec; cp -r /root/perf/tree/digital /root/perf/treec; cd /root/perf/treec
export PERFLOG=/root/perf/out/check3.log; rm -f $PERFLOG
for r in 1 2 3; do for n in "Digital Friendship" "Digital Coins" "Digital Denominated Coins" "Digital Bonds"; do python3 -I /root/perf/bin/timed.py "$n" python3 $1 "$n" > "/root/perf/out/check_${n// /_}.txt" 2>&1; done; done
sort $PERFLOG; tail -n 3 /root/perf/out/check_Digital_*.txt | cut -c1-200
