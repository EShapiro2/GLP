#!/bin/bash
# the same course on the original program with each view and notice printed: do the acts commit, and is any refused?
n=$1; d=/home/user/wt/old/programs/vglp/cva/tmp_b_v$n; mkdir -p $d
sed 's/^bench_out(\[_|Os\]) :- bench_out(Os?)\./bench_out([X|Os]) :- send_to_user([X?]), bench_out(Os?)./' /home/user/wt/old/programs/vglp/cva/tmp_b_$n/self.glp > $d/self.glp
/root/perf/bin/go.sh old v$n "$(sed -n 1p /root/perf/out/goal_$n)" > /root/perf/out/ver_$n 2>&1
echo "== $n refused: $(grep -c '^refused' /root/perf/out/ver_$n)"; for a in alice bob carol; do grep "view($a" /root/perf/out/ver_$n | tail -1 | cut -c1-900; done
