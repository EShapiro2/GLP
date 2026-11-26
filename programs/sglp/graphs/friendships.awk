# programs/sglp/graphs/friendships.awk: the social graph a run over a canonical
# CVA platform extending Friendship built, from its log alone
# (programs/sglp/graphs/README.md):
#
#   awk -f programs/sglp/graphs/friendships.awk <log>
#   awk -v edges=1 -f programs/sglp/graphs/friendships.awk <log>
#
# A friendship is a pair a < b whose last views each show friend(the other).
# It prints the agents, the friendships, those one side shows alone, the
# simulated second at which the last friendship first showed on both sides,
# the least and the most friends of an agent, and the proposals: how many, how
# many an agent proposed again, and how many of an agent's own were refused.
# With edges=1 it first prints each friendship, "friend a b", a < b, in order.
BEGIN { FS = "\t" }
NF == 4 && $3 == "output" && $4 ~ /^view\(/ {
    a = $2 + 0; if (a > n) n = a
    t = $4; me[a] = t; sub(/^view\(/, "", me[a]); sub(/,.*/, "", me[a])
    s = t; sub(/^view\([^,]*, \[/, "", s); sub(/\], \[.*/, "", s)
    last[a] = s
    while (match(s, /friend\([^)]*\)/)) {
        k = substr(s, RSTART + 7, RLENGTH - 8); gsub(/"/, "", k)
        if (!((a, k) in seen)) seen[a, k] = $1 + 0
        s = substr(s, RSTART + RLENGTH)
    }
}
NF == 4 && $3 ~ /^Request/ && $4 ~ /^propose\(/ {
    p++; if (($2, $4) in prop) again++; prop[$2, $4] = 1
}
NF == 4 && $3 == "output" && $4 ~ /^refused\(/ {
    r = $4; sub(/^refused\([a-z_]*\(/, "", r); sub(/[,)].*/, "", r); gsub(/[" ]/, "", r)
    own[$2 + 0, r] = 1; rq[$2 + 0] = r
    if (r == me[$2 + 0]) refused++
}
END {
    for (a = 1; a <= n; a++) key[me[a]] = a
    e = 0; one = 0; built = 0; lo = -1; hi = 0
    for (a = 1; a <= n; a++) {
        s = last[a]; d = 0
        while (match(s, /friend\([^)]*\)/)) {
            k = substr(s, RSTART + 7, RLENGTH - 8); gsub(/"/, "", k); s = substr(s, RSTART + RLENGTH)
            b = key[k]; d++
            if (index(last[b], "friend(" me[a] ")") || index(last[b], "friend(\"" me[a] "\")")) {
                if (a < b) {
                    e++; t1 = seen[a, k]; t2 = seen[b, me[a]]; t = (t1 > t2 ? t1 : t2); if (t > built) built = t
                    if (edges) printf "friend %d %d\n", a, b
                }
            } else one++
        }
        if (lo < 0 || d < lo) lo = d; if (d > hi) hi = d
    }
    printf "agents %d\n", n
    printf "friendships %d, shown by one side alone %d\n", e, one
    printf "built at %.2f s (%.1f h)\n", built, built / 3600
    printf "friends per agent %d to %d\n", lo, hi
    printf "proposals %d, proposed again %d, own refused %d\n", p, again + 0, refused + 0
}
