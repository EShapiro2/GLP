# save-cost.sh: what a save costs that a loss of power does not undo, on the
# phone of adb: a file of 55 KB written over an older one of its size and
# flushed, in turn on two files, 40 times; the time of each in milliseconds,
# in order.  Beside it the same with no flush.  Run in the phone's own shell.
d=/data/local/tmp/save-cost; mkdir -p $d; cd $d
dd if=/dev/urandom of=state bs=1024 count=55 2> /dev/null
cp state a; cp state b; sync
for how in notrunc,fsync notrunc; do
  i=0; : > t
  while [ $i -lt 40 ]; do
    f=a; [ $((i % 2)) = 1 ] && f=b
    dd if=state of=$f bs=56320 conv=$how 2>&1 | grep -o '[0-9.]* s,' >> t
    i=$((i + 1))
  done
  echo "$how, seconds: $(sort -n t | tr '\n' ' ')"
done
grep " /data " /proc/mounts
rm -r $d
# A file flushed, renamed and its directory flushed, as the app's store does.
# Each time has the start of three commands in it; "nothing to flush" has it
# alone, and the difference is the cost.
mkdir -p $d; cd $d; dd if=/dev/urandom of=state bs=1024 count=55 2> /dev/null; sync
for how in "sure save" "nothing to flush"; do
  i=0; : > /data/local/tmp/t
  while [ $i -lt 40 ]; do
    if [ "$how" = "sure save" ]; then
      a=$(date +%s%N); dd if=state of=next bs=56320 conv=fsync 2> /dev/null; mv next kept; fsync .; b=$(date +%s%N)
    else
      a=$(date +%s%N); dd if=state of=/dev/null bs=56320 2> /dev/null; mv --help > /dev/null; fsync .; b=$(date +%s%N)
    fi
    echo $(((b - a) / 10000)) >> /data/local/tmp/t; i=$((i + 1))
  done
  echo "$how, in hundredths of a millisecond: $(sort -n /data/local/tmp/t | tr '\n' ' ')"
done
rm -r $d /data/local/tmp/t
