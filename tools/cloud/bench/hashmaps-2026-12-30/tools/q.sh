# q.sh <reps> <cases...>: base, old new-engine, shortened
W="${WIP:+--tree /home/user/GLP-wip}"
cd /home/user/GLP
python3 -I tools/cloud/bench/run_cases.py "$1" --tree /home/user/GLP-base $W --tree /home/user/GLP --out /home/user/tmp/q.json "${@:2}" 2>&1 | tail -40
