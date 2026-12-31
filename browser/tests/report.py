#!/usr/bin/env python3
"""report.py TITLE: prints what the tests found, each line as a note of the run."""
import glob
import re
import sys
import xml.etree.ElementTree as ET

title = sys.argv[1]


def note(kind, text):
    print(f"::{kind} title={title}::" + text[:3500].replace("%", "%25").replace("\n", "%0A"))


for f in glob.glob("out/webview.txt"):
    note("notice", open(f).read())
files = glob.glob("app/build/**/TEST-*.xml", recursive=True)
if not files:
    note("error", "no results")
lines = []
for f in files:
    for case in ET.parse(f).iter("testcase"):
        bad = case.find("failure")
        bad = case.find("error") if bad is None else bad
        lines.append(("FAILED " if bad is not None else "passed ") + case.get("name") + " " + case.get("time", ""))
        if bad is not None:
            note("error", case.get("name") + "\n" + (bad.text or "")[:3000])
note("notice", "\n".join(lines))
for f in glob.glob("out/tries.txt"):
    tries = [re.sub(r"^.*?LeaveTest: ", "", x) for x in open(f).read().splitlines() if "LeaveTest: " in x]
    note("notice", "\n".join(tries))
