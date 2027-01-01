P=/home/user/wt/new/programs/vglp/cva/platform
i=0; ls /home/user/wt/cas/calculus/digital | while read d; do echo "$d"; done | xargs -P4 -I{} sh -c 'n=$(echo "{}" | tr - " "); k=$(echo "{}" | tr "A-Z-" "a-z_"); sh '$P'/term.sh ~/perf/tree/digital /home/user/wt/cas/calculus/digital "$n" > ~/perf/term/$k.term 2> ~/perf/term/$k.err || echo "FAIL {}"'
