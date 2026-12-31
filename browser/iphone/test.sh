#!/bin/bash
# test.sh: the tests of the Browser on a simulator of iOS 26 or later.  They need
# sudo: the sites of the tests are names of this machine, at the web's own ports.
# The last lines are PASSED or FAILED, each result, and the pictures.
set -uo pipefail
cd "$(dirname "$0")"
out=/tmp/browser-iphone; rm -rf "$out"; mkdir -p "$out"
fail() { echo FAILED; echo "$1"; tail -40 "$out"/*.log; exit 0; }

# A run whose line in run.txt has "only testX" makes that test alone.
one=$(tail -1 run.txt | sed -n 's/.*only \(test[A-Za-z]*\).*/\1/p')
rm -f ~/Library/Logs/DiagnosticReports/BrowserPage*

# An authority and a certificate, made afresh and kept nowhere.
t=$(mktemp -d)
# The configuration is of this test: that of the machine may add an extension twice,
# and then no phone trusts the authority.
printf '[req]\ndistinguished_name=dn\nx509_extensions=ca\nprompt=no\n[dn]\nCN=Grassroots Browser test\n[ca]\nbasicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign\nsubjectKeyIdentifier=hash\n' > "$t/ca.cnf"
openssl req -x509 -newkey rsa:2048 -nodes -sha256 -days 30 -config "$t/ca.cnf" -keyout "$t/ca.key" -out "$t/ca.pem" 2>/dev/null || fail "no authority"
openssl req -newkey rsa:2048 -nodes -keyout "$t/s.key" -out "$t/s.csr" -subj "/CN=hers.test" 2>/dev/null
printf 'subjectAltName=DNS:hers.test,DNS:second.test,DNS:other.test\nextendedKeyUsage=serverAuth\n' > "$t/ext"
openssl x509 -req -sha256 -in "$t/s.csr" -CA "$t/ca.pem" -CAkey "$t/ca.key" -CAserial "$t/srl" -CAcreateserial -days 30 -extfile "$t/ext" -out "$t/s.pem" 2>/dev/null || fail "no certificate"
grep -q hers.test /etc/hosts || echo "127.0.0.1 hers.test second.test other.test" | sudo tee -a /etc/hosts > /dev/null
sudo python3 web.py "$t/s.pem" "$t/s.key" > "$out/web.log" 2>&1 &
trap 'sudo pkill -f "web.py $t"; rm -rf "$t"' EXIT

xcodegen generate --quiet || fail "no project"
id=$(xcrun simctl list devices available --json | python3 -c '
import json, sys
d = json.load(sys.stdin)["devices"]
r = sorted((k for k in d if "iOS-" in k and d[k]), key=lambda k: [int(x) for x in k.split("iOS-")[1].split("-")])
x = next(x for x in d[r[-1]] if "iPhone" in x["name"])
print(x["name"], r[-1].split(".")[-1], file=sys.stderr)
print(x["udid"])' 2> "$out/device.txt")
xcrun simctl boot "$id" 2>/dev/null &
xcodebuild -project Browser.xcodeproj -scheme BrowserHost -destination "id=$id" -derivedDataPath out/dd build-for-testing > "$out/build.log" 2>&1 ||
  { grep -E "error:|BUILD FAILED" "$out/build.log" | sort -u | head -30 > "$out/errors.log"; rm "$out/build.log"; fail "no build"; }
xcrun simctl bootstatus "$id" > /dev/null
xcrun simctl keychain "$id" add-root-cert "$t/ca.pem" || fail "the simulator does not take the authority"
# What is wrong with the app, if the phone does not take it.
app=out/dd/Build/Products/Debug-iphonesimulator/BrowserHost.app
xcrun simctl install "$id" "$app" > "$out/install.log" 2>&1 || {
  for i in $(find "$app" -name Info.plist); do echo "$i"; plutil -p "$i"; done >> "$out/install.log"
  for i in $(find "$app" -name "*.appexpt"); do plutil -p "$i"; done >> "$out/install.log"
  find out/dd/Build/Intermediates.noindex -name "*xtension*" -o -name "*constvalues*" | grep -i brow >> "$out/install.log"
  for i in $(find out/dd/Build/Intermediates.noindex -path "*BrowserPage*" -name "BrowserExtension*constvalues*"); do cat "$i"; done >> "$out/install.log"
  grep -i "extensionpoint\|extractappint\|constvalues\|warning:" "$out/build.log" | cut -c1-900 | head -20 >> "$out/install.log"
  (cd ../iphone-test && xcodegen generate --quiet && xcodebuild -project BrowserTest.xcodeproj -scheme BrowserTest -destination "id=$id" -derivedDataPath out/dd build > out-build.log 2>&1
   plutil -p out/dd/Build/Products/Debug-iphonesimulator/BrowserTest.app/Extensions/*.appex/Info.plist
   for i in $(find out/dd/Build/Intermediates.noindex -path "*BrowserPage*" -name "Page*constvalues*"); do cat "$i"; done) >> "$out/install.log" 2>&1
  rm -f "$out/build.log"; echo FAILED; sed 's/^/install: /' "$out/install.log"; exit 0; }
# Whether the web is up, and whether this machine finds its certificate good.
for i in $(seq 20); do curl -skv https://hers.test/page > "$out/web-try.log" 2>&1 && break; sleep 1; done
grep -q "HTTP/1.*200" "$out/web-try.log" || fail "no web"
openssl verify -CAfile "$t/ca.pem" "$t/s.pem" > "$out/trust.log" 2>&1
curl -sv --cacert "$t/ca.pem" https://hers.test/page 2>&1 | grep -i "ssl\|certificate" >> "$out/trust.log"
openssl version >> "$out/trust.log"; openssl x509 -in "$t/ca.pem" -noout -text | grep -A1 "X509v3" >> "$out/trust.log"
xcodebuild -project Browser.xcodeproj -scheme BrowserHost -destination "id=$id" -derivedDataPath out/dd ${one:+-only-testing:BrowserUITests/BrowserTests/$one} test-without-building > "$out/test.log" 2>&1
code=$?
if [ $code = 0 ] && ! grep -q "^NO" "$out/results.txt"; then echo PASSED; else echo FAILED; fi
cut -c1-300 "$out/device.txt" "$out/results.txt"; [ $code = 0 ] || sed "s/^/trust: /" "$out/trust.log" | cut -c1-200
grep -E "^Test Case.*(passed|failed)|error:" "$out/test.log" | cut -c1-300
# Where the Browser broke, if it did.
for f in $(ls ~/Library/Logs/DiagnosticReports/BrowserPage*.ips 2>/dev/null | head -2); do python3 crash.py "$f"; done
for f in "$out"/*.png; do
  sips -s format jpeg -s formatOptions 60 --resampleWidth 390 "$f" --out "${f%.png}.jpg" > /dev/null 2>&1
  echo "picture out/$(basename "${f%.png}").jpg $(base64 -i "${f%.png}.jpg" | tr -d '\n')"
done
