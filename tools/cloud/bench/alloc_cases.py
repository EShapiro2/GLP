#!/usr/bin/env python3
"""alloc_cases.py: what the engine allocates in each reduction, by kind of record.

  python3 -I alloc_cases.py <out.json> [case or group ...]

Runs each case to the middle of its run and then a window of some thousands of tries (alloc_bench.dart), under
Dart's just-in-time compiler, whose service has the allocation profile.  The records are those of the compiled
engine, but for the few that its compiler removes.  The cases run four at a time: nothing here is timed."""
import concurrent.futures, json, os, subprocess, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_cases as rc

# The virtual machine's own objects, of the just-in-time compiler and the service.
MACHINE = {"ICData", "Instructions", "Field", "ObjectPool", "CodeSourceMap", "PcDescriptors", "Code", "WeakArray", "TypeArguments",
           "_TypeParameter", "Function", "_FunctionType", "_Type", "_Uint8List", "_Uint8ArrayView", "_Int8List", "_OneByteString",
           "CompressedStackMaps", "MegamorphicCache", "SubtypeTestCache", "ExceptionHandlers", "LocalVarDescriptors", "Class", "Script",
           "UnlinkedCall", "SingleTargetCache", "MonomorphicSmiableCall", "WeakSerializationReference", "Library", "LoadingUnit",
           "FfiTrampolineData", "ClosureData", "TypeParameters", "_RecordType", "KernelProgramInfo", "Namespace", "PatchClass"}
KINDS = [
    ("heap: cells, terms, variables", {"HeapCell", "VarRef", "Pointer", "StructTerm", "ConstTerm", "WriterContent"}),
    ("goal records", {"GoalRecord", "GoalRef", "CallEnv"}),
    ("suspension records", {"SuspensionRecord", "SuspensionListNode"}),
    ("hash maps and sets, but for their lists", {"_Map", "_Set", "_Uint32List", "_ConstMap", "_ConstSet", "MapEntry", "_CompactEntriesIterator", "_CompactIterator", "_CompactKeysIterator", "_CompactValuesIterator", "_CompactIterable",
                             "_CompactIterableImmutable", "_CompactKeysIterable", "_CompactValuesIterable", "_CompactEntriesIterable", "_CompactIteratorImmutable", "_HashMap", "_HashMapEntry"}),
    ("lists: arguments, and the entries of the maps", {"_List", "_GrowableList", "SubListIterable", "ListIterator", "_ArrayIterator"}),
]

def one(case, tries, tmp):
    window = 6000
    src = f"{rc.REPO}/glp_runtime/bin/alloc_bench_{os.getpid()}.dart"
    while True:
        cmd = rc.command("", rc.REPO, case, tmp)[1:]
        cmd[1] = str(tries // 2)
        p = subprocess.run(["dart", "--enable-vm-service=0", "--no-dds", "--disable-service-auth-codes", "--new_gen_semi_max_size=2048",
                            "--verbose_gc", src, str(window), *cmd], cwd=f"{rc.REPO}/glp_runtime", stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        if "run ends" not in p.stdout: sys.exit(f"{case['name']}: no result\n{p.stdout[-1500:]}")
        if "Scavenge" not in p.stdout.split("run begins")[1].split("run ends")[0]: break
        window //= 2
    r = json.loads([l for l in p.stdout.splitlines() if l.startswith('{"reductions"')][-1])
    n = r["reductions"]
    made = [m for m in r["made"] if m[0] not in MACHINE]
    res = {"window_reductions": n, "bytes": sum(m[2] for m in made) / n, "objects": sum(m[1] for m in made) / n,
           "kinds": {k: sum(m[2] for m in made if m[0] in cl) / n for k, cl in KINDS},
           "classes": {m[0]: [round(m[1] / n, 3), round(m[2] / n, 1)] for m in made}}
    res["kinds"]["other"] = res["bytes"] - sum(res["kinds"].values())
    return res

def main():
    import platforms
    cases = rc.select(sys.argv[2:])
    tries = {}
    for f in ("classic", "real"):
        for x in json.load(open(f"{rc.HERE}/baseline-2026-12-29-2172ffc/{f}.json")): tries[x["case"]] = x["runs"][0]["tries"]
    src = f"{rc.REPO}/glp_runtime/bin/alloc_bench_{os.getpid()}.dart"
    open(src, "w").write(open(f"{rc.HERE}/alloc_bench.dart").read())
    try:
        with tempfile.TemporaryDirectory() as tmp, concurrent.futures.ThreadPoolExecutor(4) as ex:
            for c in cases:
                if c.get("platform") and not os.path.isdir(f"{rc.REPO}/programs/{c['load'][0]}"): platforms.write(rc.REPO, c["name"])
            res = dict(zip([c["name"] for c in cases], ex.map(lambda c: one(c, tries[c["name"]], tmp), cases)))
    finally:
        os.remove(src)
    json.dump(res, open(sys.argv[1], "w"), indent=1)
    for c, r in res.items():
        print(f"{c}: {r['bytes']:.0f} bytes and {r['objects']:.0f} objects a reduction ({r['window_reductions']} reductions); " +
              ", ".join(f"{k} {100 * v / r['bytes']:.0f}%" for k, v in r["kinds"].items()))

if __name__ == "__main__":
    main()
