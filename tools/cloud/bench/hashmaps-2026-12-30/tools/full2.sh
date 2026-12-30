cd /home/user/GLP
for g in classic real platform; do
python3 -I tools/cloud/bench/run_cases.py 5 --tree /home/user/GLP-base --tree /home/user/GLP --out /home/user/tmp/m2_$g.json $g > /home/user/tmp/m2_$g.txt 2>&1
done
PERF=/usr/lib/linux-tools-6.8.0-163/perf python3 -I tools/cloud/bench/profile_cases.py /home/user/tmp/prof3.json > /home/user/tmp/prof3.txt 2>&1
echo alldone > /home/user/tmp/m2_done
