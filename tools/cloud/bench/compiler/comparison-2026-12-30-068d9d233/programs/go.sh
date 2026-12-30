#!/bin/bash
# go.sh old|new NAME GOAL...: runs the goals in one session, with reductions
s=$1; n=$2; shift 2
if [ $s = old ]; then R=/home/user/wt/old; E=glp_repl_exe_ivmat; d=../programs/vglp/cva/tmp_b_$n/; else R=${NEWROOT:-/home/user/wt/new}; E=glp_repl_exe; d=../programs/vglp/cva/tmp.perf/b_$n/; fi
cd $R/glp_runtime; { echo ":limit 2000000000"; echo "$d"; echo ":reductions"; for g in "$@"; do echo "$g"; done; echo ":quit"; } | bin/$E
