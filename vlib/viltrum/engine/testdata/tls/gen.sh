#!/usr/bin/env bash
# Writes the certificates the https upstream tests use (client_linux_test.v), here. Test only.
# Needs OpenSSL 3.4 or later (-not_before); in Git Bash set MSYS2_ARG_CONV_EXCL=/CN=.
#   ca.crt       a root, whose key is thrown away
#   up.crt       localhost and 127.0.0.1, with the intermediate that signed it
#   expired.crt  the same names, over since 2021
#   other.crt    another host's
#   up.key       the key of all three
set -euo pipefail
cd "$(dirname "$0")"
t=$(mktemp -d)
trap 'rm -rf "$t"' EXIT
key() { openssl ecparam -name prime256v1 -genkey -noout | openssl pkcs8 -topk8 -nocrypt -out "$1"; }
# sign NAME SUBJECT EXTENSIONS ISSUER_CERT ISSUER_KEY FROM TO: the certificate of $t/NAME.key
sign() {
	openssl req -new -key "$t/$1.key" -subj "$2" -out "$t/$1.csr"
	printf '%b' "$3" > "$t/$1.ext"
	openssl x509 -req -in "$t/$1.csr" -CA "$4" -CAkey "$5" -set_serial "0x$(openssl rand -hex 8)" \
		-not_before "$6" -not_after "$7" -extfile "$t/$1.ext" -out "$t/$1.crt"
}
from=20260101000000Z
to=21260101000000Z
ca='basicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign\n'
key "$t/root.key"
openssl req -x509 -new -key "$t/root.key" -subj "/CN=viltrum test root" -not_before $from -not_after $to \
	-addext basicConstraints=critical,CA:TRUE -addext keyUsage=critical,keyCertSign,cRLSign -out ca.crt
key "$t/mid.key"
sign mid "/CN=viltrum test intermediate" "$ca" ca.crt "$t/root.key" $from $to
key up.key
for n in up expired other; do cp up.key "$t/$n.key"; done
here='subjectAltName=DNS:localhost,IP:127.0.0.1\n'
sign up "/CN=upstream" "$here" "$t/mid.crt" "$t/mid.key" $from $to
sign expired "/CN=upstream" "$here" "$t/mid.crt" "$t/mid.key" 20200101000000Z 20210101000000Z
sign other "/CN=upstream" 'subjectAltName=DNS:other.example\n' "$t/mid.crt" "$t/mid.key" $from $to
for n in up expired other; do cat "$t/$n.crt" "$t/mid.crt" > $n.crt; done
