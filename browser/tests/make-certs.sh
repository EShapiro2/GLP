#!/bin/sh
# make-certs.sh: an authority and a certificate for the test's sites, made
# afresh at each build and kept nowhere.  Only the debug build trusts them.
set -eu
cd "$(dirname "$0")/.."
t=$(mktemp -d); trap 'rm -rf "$t"' EXIT
raw=app/src/debug/res/raw; assets=app/src/androidTest/assets
mkdir -p "$raw" "$assets"
openssl req -x509 -newkey rsa:2048 -nodes -days 30 -keyout "$t/ca.key" -out "$raw/test_ca.pem" -subj "/CN=Grassroots Browser test" \
  -addext "basicConstraints=critical,CA:TRUE" -addext "keyUsage=critical,keyCertSign" 2>/dev/null
openssl req -newkey rsa:2048 -nodes -keyout "$t/s.key" -out "$t/s.csr" -subj "/CN=hers.test" 2>/dev/null
echo "subjectAltName=DNS:hers.test,DNS:sub.hers.test,DNS:second.test,DNS:other.test
extendedKeyUsage=serverAuth" > "$t/ext"
openssl x509 -req -in "$t/s.csr" -CA "$raw/test_ca.pem" -CAkey "$t/ca.key" -CAserial "$t/srl" -CAcreateserial -days 30 -extfile "$t/ext" -out "$t/s.pem" 2>/dev/null
# The forms that every Android reads.
openssl pkcs12 -export -inkey "$t/s.key" -in "$t/s.pem" -out "$assets/server.p12" -passout pass:test \
  -keypbe PBE-SHA1-3DES -certpbe PBE-SHA1-3DES -macalg sha1
