export PERF=/usr/lib/linux-tools-6.8.0-163/perf
cd /home/user/GLP; python3 -I tools/cloud/bench/profile_cases.py /home/user/tmp/prof.json "$@"
python3 - <<'P'
import json
d=json.load(open('/home/user/tmp/prof.json'))
for c,x in d.items():
    n=x['samples']; print('==',c,n)
    print(' ; '.join(f"{100*v/n:.1f} {k}" for k,v in list(x['leaves'].items())[:34]))
    print('  CALLERS', ' ; '.join(f"{100*v/n:.1f} {k}" for k,v in list(x['callers'].items())[:24]))
P
