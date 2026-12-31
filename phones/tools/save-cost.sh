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
