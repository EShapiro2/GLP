#!/bin/bash
# all.sh: compiles every digital contract to its app with the new pipeline, four at a time
export PATH=/home/user/sdk/dart-sdk/bin:$PATH; N=/home/user/wt/new; cd $N; O=programs/vglp/cva/tmp.perf/all; rm -rf $O; mkdir -p $O /root/perf/all; rm -f /root/perf/all/*
export GLPEXE=$N/glp_runtime/bin/glp_repl_exe GLPC=/root/perf/bin/glpc PERFLOG=/root/perf/all/repl.log APP=1
one() { k=$1; PERFLOG=/root/perf/all/times python3 -I /root/perf/bin/timed.py $k env PERFLOG=/root/perf/all/repl.log sh programs/vglp/cva/platform/compile.sh /root/perf/term/$k.term programs/vglp/cva/tmp.perf/all/$k > /root/perf/all/$k.log 2>&1; }
export -f one; ls /root/perf/term | sed 's/.term$//;/\.err$/d' | xargs -P4 -I{} bash -c 'one {}'; echo done > /root/perf/all/finished
