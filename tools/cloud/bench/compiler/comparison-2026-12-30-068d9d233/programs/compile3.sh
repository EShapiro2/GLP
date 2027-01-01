#!/bin/bash
# compile3.sh ROUND: compile time by step, one contract at a time and nothing else running, both sides in turn
export PATH=/home/user/sdk/dart-sdk/bin:$PATH
P=/root/perf; N=${NEWROOT:-/home/user/wt/new}; O=/home/user/wt/old; D=programs/vglp/cva/platform; T="python3 -I $P/bin/timed.py"; r=$1
rm -rf $N/programs/vglp/cva/tmp.perf/c3
for n in friendship:Friendship:"Digital Friendship" coins:Coins:"Digital Coins" denominated_coins:Denominated-Coins:"Digital Denominated Coins" bonds:Bonds:"Digital Bonds"; do
  IFS=: read -r k c t <<< "$n"; export PERFLOG=$P/out/c3${TAG}_$r.log
  cd $N; export GLPC=$P/bin/glpc GLPEXE=$N/glp_runtime/bin/glp_repl_exe; mkdir -p programs/vglp/cva/tmp.perf/c3
  $T "new:$k:term" sh $D/term.sh $P/tree/digital /home/user/wt/cas/calculus/digital "$t" > $P/out/c3.term
  cmp -s $P/out/c3.term $P/term/digital_$k.term || echo "term differs $k"
  $T "new:$k:plain" sh $D/compile.sh $P/out/c3.term programs/vglp/cva/tmp.perf/c3/p$k $D/network.test.txt $D/test.glp.txt $P/drv/new.glp.txt $D/script.glp.txt $D/minutes.test.txt > /dev/null 2>&1
  APP=1 $T "new:$k:app" sh $D/compile.sh $P/out/c3.term programs/vglp/cva/tmp.perf/c3/a$k > /dev/null 2>&1
  cd $O; export GLPEXE=$O/glp_runtime/bin/glp_repl_exe_ivmat
  $T "old:$k:cascade" bash cascade.sh $k --check > $P/out/c3_old_$k.txt 2>&1
done
