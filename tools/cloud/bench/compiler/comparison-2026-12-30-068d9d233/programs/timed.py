import os,sys,time,resource,subprocess
# timed.py LABEL CMD...: runs CMD, appends "LABEL wall user maxrssMB exit" to $PERFLOG
t=time.monotonic(); p=subprocess.Popen(sys.argv[2:]); _,st,ru=os.wait4(p.pid,0); w=time.monotonic()-t
open(os.environ['PERFLOG'],'a').write('%s\t%.2f\t%.2f\t%d\t%d\n'%(sys.argv[1],w,ru.ru_utime,ru.ru_maxrss//1024,os.waitstatus_to_exitcode(st)))
sys.exit(os.waitstatus_to_exitcode(st))
