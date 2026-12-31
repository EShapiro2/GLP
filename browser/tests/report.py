#!/usr/bin/env python3
"""report.py: prints what the tests found.  The first line is PASSED or FAILED."""
import base64
import glob
import re
import xml.etree.ElementTree as ET

cases = {}
for f in glob.glob("*app/build/**/TEST-*.xml", recursive=True):
    kind = "link" if f.startswith("testapp") else "emulator" if "ndroidTest" in f else "machine"
    for case in ET.parse(f).iter("testcase"):
        bad = case.find("failure")
        bad = case.find("error") if bad is None else bad
        cases[kind, case.get("name")] = None if bad is None else (bad.text or bad.get("message") or "")[:3000]
there = {kind for kind, _ in cases}
good = there == {"emulator", "link", "machine"} and all(v is None for v in cases.values())
print("PASSED" if good else "FAILED")
for kind in ("machine", "emulator", "link"):
    if kind not in there:
        print(f"no test ran: {kind}")
for (kind, name), bad in sorted(cases.items()):
    print("passed" if bad is None else "failed", kind, name)
    if bad:
        print(bad)
for f in glob.glob("out/webview.txt"):
    print(open(f).read())
for f in glob.glob("out/tries.txt"):
    for line in open(f):
        if "LeaveTest: " in line:
            print(re.sub(r"^.*?LeaveTest: ", "try ", line.rstrip()))
# The log of a run is all that a session can read, so the last lines of the engine
# and the pictures of the screen are in it.
for f in glob.glob("out/chromium.txt"):
    for line in open(f, errors="replace").read().splitlines()[-25:]:
        print("engine", line[:200])
for f in sorted(glob.glob("out/*.jpg")):
    print("picture", f, base64.b64encode(open(f, "rb").read()).decode())
