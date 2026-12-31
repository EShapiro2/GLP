#!/usr/bin/env python3
"""crash.py FILE: why a program broke and where, from its report by the phone."""
import json
import sys

text = open(sys.argv[1]).read()
d = json.loads(text[text.index("\n"):])
print("broke:", d.get("captureTime"), json.dumps(d.get("exception")), json.dumps(d.get("termination")), json.dumps(d.get("asi")))
images = d.get("usedImages", [])
for name, frames in [("last exception", d.get("lastExceptionBacktrace"))] + [
        ("thread %s %s" % (i, t.get("queue", "")), t["frames"]) for i, t in enumerate(d.get("threads", [])) if t.get("triggered")]:
    print("broke in", name)
    for f in (frames or [])[:30]:
        print("  ", images[f["imageIndex"]].get("name"), f.get("symbol"), f.get("sourceFile", ""), f.get("sourceLine", ""))
