#!/bin/bash
# large.sh KEY RECORD: the compile time of one large contract, the new one with its app and then the original, one after the other
export PATH=/home/user/sdk/dart-sdk/bin:$PATH; k=$1; P=/root/perf; N=/home/user/wt/new2; O=/home/user/wt/old; T="python3 -I $P/bin/timed.py"; export PERFLOG=$P/out/large_$k.log
cd $N; export GLPC=$P/bin/glpc GLPEXE=$N/glp_runtime/bin/glp_repl_exe
APP=1 $T "new:$k:app" sh programs/vglp/cva/platform/compile.sh $P/term/digital_$k.term programs/vglp/cva/tmp.perf/large_$k > $P/out/large_new_$k.txt 2>&1
cd $O; export GLPEXE=$O/glp_runtime/bin/glp_repl_exe_ivmat
$T "old:$k:cascade" bash cascade.sh $k --check > $P/out/large_old_$k.txt 2>&1
echo finished >> $P/out/large_$k.done
