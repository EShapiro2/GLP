#!/usr/bin/env python3
"""probe.py: writes logs of a friend's page in Page/PageView.swift of this checkout, for a run
of test.sh whose line in run.txt says "probe"."""
p = "Page/PageView.swift"
s = open(p).read()


def put(old, new):
    global s
    assert s.count(old) == 1, old
    s = s.replace(old, new)


put("import WebKit\n", "import WebKit\nimport os\nfunc note(_ text: String) { os_log(\"PAGE %{public}@\", text) }\n")
put("                    guard waiting.remove(id) != nil else { return }\n                    task.didReceive(HTTP",
    "                    note(\"answer \\(page.prefix(12)) waits \\(waiting.contains(id)) \\(webView.window != nil) \\(webView.bounds)\")\n                    guard waiting.remove(id) != nil else { return }\n                    task.didReceive(HTTP")
put("                    task.didFinish()\n", "                    task.didFinish()\n                    note(\"given\")\n")
put("func webView(_ webView: WKWebView, stop task: any WKURLSchemeTask) { ", "func webView(_ webView: WKWebView, stop task: any WKURLSchemeTask) { note(\"stop\"); ")
put("            guard let url = task.request.url, task", "            note(\"asked \\(String(describing: task.request.url)) of \\(String(describing: task.request.mainDocumentURL))\")\n            guard let url = task.request.url, task")
put("        decisionHandler(response.canShow", "        note(\"response \\(response.response.mimeType ?? \"none\") \\(response.canShowMIMEType)\")\n        decisionHandler(response.canShow")
put("        guard let url, url.absoluteString != \"about:blank\" else { return }\n", "        note(\"commit \\(url?.absoluteString ?? \"none\")\")\n        guard let url, url.absoluteString != \"about:blank\" else { return }\n")
put("didFinish navigation: WKNavigation!) {\n", "didFinish navigation: WKNavigation!) {\n        note(\"finish \\(webView.window != nil) \\(webView.bounds)\")\n")
put("        let error = error as NSError\n", "        let error = error as NSError\n        note(\"fail \\(error)\")\n")
put("DidTerminate(_ webView: WKWebView) { ", "DidTerminate(_ webView: WKWebView) { note(\"the engine ended\"); ")
put("    func close() {\n", "    func close() {\n        note(\"close\")\n")
open(p, "w").write(s)
