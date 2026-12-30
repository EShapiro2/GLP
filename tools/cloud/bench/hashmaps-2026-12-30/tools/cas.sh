# cas.sh <tree> : take rows from the queue till it is empty
Q=/home/user/tmp/queue.txt
while :; do
  r=$(flock $Q.lock sh -c "head -1 $Q; sed -i 1d $Q")
  [ -z "$r" ] && break
  (cd $1; bash cascade.sh $r --check > "/home/user/tmp/cas/${r// /+}.txt" 2>&1; echo "exit $?" >> "/home/user/tmp/cas/${r// /+}.txt")
done
