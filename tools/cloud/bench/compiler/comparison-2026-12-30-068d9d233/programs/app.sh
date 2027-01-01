#!/bin/bash
# the new program with its app, buttons and screens: K payments of one coin, by a person who presses, and one who says yes
P=/root/perf; N=${NEWROOT:-/home/user/wt/new}; D=programs/vglp/cva/platform; cd $N; O=programs/vglp/cva/tmp.perf
export GLPEXE=$N/glp_runtime/bin/glp_repl_exe GLPC=$P/bin/glpc PERFLOG=$P/x.log
for n in friendship coins denominated_coins bonds; do [ -d $O/s_$n ] || APP=1 sh $D/compile.sh $P/term/digital_$n.term $O/s_$n $D/network.test.txt $D/app.test.txt $D/minutes.test.txt > $P/out/s_$n.log 2>&1 & done; wait
goal() { local s="" i; for i in $(seq 1 $1); do s="$s,press('Pay',[bob,alice,coin],[1]),has_atom(note,[alice,coin,$((40-i))])"; done
 echo "scene([actor(alice,is_person,[clock(1),undertakes_it,press('Acquaint',[],[bob]),press('Issue',[],[40,coin]),has_atom(note,[alice,coin,40])$s]),actor(bob,is_person,[yes_to_all,clock(1),undertakes_it])])."; }
{ echo ":limit 2000000000"; echo "../$O/s_coins/"; echo ":reductions"; for k in 0 1 2 6; do goal $k; done; echo ":quit"; } | (cd glp_runtime; time bin/glp_repl_exe) > $P/out/app_coins 2>&1
grep '^reductions\|^real\|^→' $P/out/app_coins; grep -c '^committed' $P/out/app_coins
