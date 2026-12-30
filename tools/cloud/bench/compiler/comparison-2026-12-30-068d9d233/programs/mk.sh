#!/bin/bash
# mk.sh: the test programs of both sides, for the contracts named
export PATH=/home/user/sdk/dart-sdk/bin:$PATH
P=/root/perf; N=${NEWROOT:-/home/user/wt/new}; O=/home/user/wt/old; D=programs/vglp/cva/platform
for n in "$@"; do
  case $n in friendship) c=Friendship;; coins) c=Coins;; bonds) c=Bonds;; denominated_coins) c=Denominated-Coins;; esac
  if [ -z "$OLDONLY" ]; then rm -rf $N/programs/vglp/cva/tmp.perf/b_$n
  (cd $N; GLPEXE=$N/glp_runtime/bin/glp_repl_exe GLPC=$P/bin/glpc PERFLOG=$P/x.log sh $D/compile.sh $P/term/digital_$n.term programs/vglp/cva/tmp.perf/b_$n $D/network.test.txt $D/test.glp.txt $P/drv/new.glp.txt $D/script.glp.txt $D/minutes.test.txt) > $P/out/b_$n.log 2>&1 & fi
  d=$O/programs/vglp/cva/tmp_b_$n; mkdir -p $d; cat $O/cascade/$c/platform.glp $P/drv/old.glp.txt > $d/self.glp
done; wait; tail -n 3 $P/out/b_*.log
