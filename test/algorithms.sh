#!/bin/bash
# The algorithms of the computable phrases of the contracts (IVMAT, Appendix B, "Computable phrases"): runs each algorithms.test.txt under programs/, or the files given, and compares each answer with the value that the file has after the goal, "goal(..., V). %% value".  A line for each goal that fails, and one for each file.  Exit 1 if a goal fails.
cd "$(dirname "$0")/../glp_runtime" || exit 2
[ $# -gt 0 ] || set -- $(find ../programs -name algorithms.test.txt | sort)
bad=0
for f in "$@"; do
    out=$(sed 's/ *%%.*//' "$f"; echo ':quit')
    out=$(printf '%s\n' "$out" | "${REPL_RUN:-bin/glpc}" 2>&1 | sed 's/^GLP> //')
    n=0; b=0
    while IFS= read -r line; do
        case "$line" in *'). %% '*) ;; *) continue ;; esac
        goal=${line%%'). %% '*}; want=${line#*'). %% '}; var=${goal##*[, (]}
        n=$((n + 1))
        if ! printf '%s\n' "$out" | grep -Fxq -- "$var = $want"; then b=$((b + 1)); echo "FAIL $f: $goal), expected $want"; fi
    done < "$f"
    echo "$f: $((n - b)) of $n"
    [ "$n" -gt 0 ] && [ "$b" -eq 0 ] || bad=1
done
exit $bad
