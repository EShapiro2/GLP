#!/usr/bin/env python3
"""probe.py: writes logs, and ways of giving a friend's page by the name of the test's page, in
Page/PageView.swift of this checkout, for a run of test.sh whose line in run.txt says "probe"."""
p = "Page/PageView.swift"
s = open(p).read()


def put(old, new):
    global s
    assert s.count(old) == 1, old
    s = s.replace(old, new)


put("""                    task.didReceive(HTTPURLResponse(url: url, statusCode: 200, httpVersion: nil, headerFields: Self.rule)!)
                    task.didReceive(Data(page.utf8))
                    task.didFinish()
""", """                    var rule = Self.rule
                    let is_ = { (name: String) in page.hasPrefix("<p>\\(name)</p>") }
                    if is_("style") { rule["Content-Security-Policy"] = nil }
                    if is_("object") { rule["Content-Security-Policy"] = "default-src 'none'; style-src 'unsafe-inline'; img-src data:" }
                    if is_("script") { rule = ["Content-Type": "text/html; charset=utf-8"] }
                    let give = {
                        NSLog("PAGE gives \\(page.prefix(12)) main \\(Thread.isMainThread) window \\(webView.window != nil) \\(webView.bounds)")
                        if is_("video") {
                            task.didReceive(URLResponse(url: url, mimeType: "text/html", expectedContentLength: page.utf8.count, textEncodingName: "utf-8"))
                        } else {
                            task.didReceive(HTTPURLResponse(url: url, statusCode: 200, httpVersion: nil, headerFields: rule)!)
                        }
                        task.didReceive(Data(page.utf8))
                        task.didFinish()
                    }
                    if is_("frame") { DispatchQueue.main.asyncAfter(deadline: .now() + 1.5, execute: give) } else { give() }
""")
put("func webView(_ webView: WKWebView, stop task: any WKURLSchemeTask) { ", "func webView(_ webView: WKWebView, stop task: any WKURLSchemeTask) { NSLog(\"PAGE stop\"); ")
put("            guard let url = task.request.url, task", "            NSLog(\"PAGE asked \\(task.request.url as Any) of \\(task.request.mainDocumentURL as Any)\")\n            guard let url = task.request.url, task")
put("        decisionHandler(response.canShow", "        NSLog(\"PAGE response \\(response.response.mimeType as Any) \\(response.canShowMIMEType)\")\n        decisionHandler(response.canShow")
put("        guard let url, url.absoluteString != \"about:blank\" else { return }\n", "        NSLog(\"PAGE commit \\(url as Any)\")\n        guard let url, url.absoluteString != \"about:blank\" else { return }\n")
put("didFinish navigation: WKNavigation!) {\n", "didFinish navigation: WKNavigation!) {\n        NSLog(\"PAGE finish \\(webView.window != nil) \\(webView.bounds)\")\n")
put("        let error = error as NSError\n", "        let error = error as NSError\n        NSLog(\"PAGE fail \\(error)\")\n")
put("DidTerminate(_ webView: WKWebView) { ", "DidTerminate(_ webView: WKWebView) { NSLog(\"PAGE the engine ended\"); ")
open(p, "w").write(s)

p = "UITests/BrowserTests.swift"
s = open(p).read()
put("            say(there && came.isEmpty, \"a friend's", "            picture(\"friend-\\(name)\")\n            say(there && came.isEmpty, \"a friend's")
open(p, "w").write(s)
