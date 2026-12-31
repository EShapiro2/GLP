#!/bin/bash
# signing-key.sh: makes the key that signs the Android files of the Sphere
# Apps, once, and gives it to GitHub as the secret SPHERE_KEYSTORE of the
# repository, for the workflows of its own branches: a pull request from a
# fork reads no secret.  The owner of the repository runs it, on a machine
# where gh is signed in.  The key is not printed, and no copy of it stays but
# the one that it keeps beside the owner's other keys, ~/.android/sphere.p12.
# It stops where that copy is there already, since phones take no update that
# another key signed; with --again it gives the same copy to GitHub again.
set -euo pipefail
repo=EShapiro2/GLP key="$HOME/.android/sphere.p12"
for c in gh openssl base64; do
  command -v "$c" > /dev/null || { echo "signing-key: no $c on this machine" >&2; exit 1; }
done
gh auth status > /dev/null 2>&1 || { echo "signing-key: run \"gh auth login\" first" >&2; exit 1; }
if [ ! -f "$key" ]; then
  mkdir -p "$(dirname "$key")"
  t=$(mktemp -d); trap 'rm -rf "$t"' EXIT
  umask 077
  openssl req -x509 -newkey rsa:3072 -sha256 -days 10000 -nodes \
    -subj "/CN=Grassroots Sphere Apps" -keyout "$t/k.pem" -out "$t/c.pem" 2> /dev/null
  openssl pkcs12 -export -name androiddebugkey -inkey "$t/k.pem" -in "$t/c.pem" -passout pass:android -out "$key"
elif [ "${1:-}" != --again ]; then
  echo "signing-key: $key is there already; with --again it is given to GitHub again" >&2; exit 1
fi
base64 < "$key" | tr -d '\n' | gh secret set SPHERE_KEYSTORE --repo "$repo"
echo done
