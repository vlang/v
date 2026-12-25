# crypto.cert_store

`crypto.cert_store` holds DER-encoded X.509 trust anchors. `Store` is a set of
trusted roots that can be assembled from DER or PEM certificates and queried with
`roots()` and `contains_der(der)`.

`system_store()!` loads the platform trust anchors:

- `SSL_CERT_FILE` selects one PEM bundle; it takes precedence over `SSL_CERT_DIR`.
- `SSL_CERT_DIR` selects a platform-separated (`;` on Windows, `:` elsewhere) list
  of directories holding PEM certificate files, read in stable name order. Files
  without a `-----BEGIN CERTIFICATE-----` marker are ignored; subdirectories are
  skipped.
- On Windows, with neither variable set, the CryptoAPI `ROOT` store is read.
- Otherwise, the first existing well-known bundle is read:
  `/etc/ssl/certs/ca-certificates.crt`, `/etc/pki/tls/certs/ca-bundle.crt`, or
  `/etc/ssl/cert.pem`.

An explicitly configured file or directory that is missing, unreadable, or
contains malformed PEM returns an error rather than falling back to another
store. `append_pem` parses every `-----BEGIN CERTIFICATE-----` block, strictly
decodes its base64 body, and rejects malformed armor or empty DER. `append_der`
rejects empty DER; duplicate certificates are ignored.

```v
import crypto.cert_store

fn main() {
	mut store := cert_store.empty_store()
	pem := '-----BEGIN CERTIFICATE-----\nYWJj\n-----END CERTIFICATE-----\n'
	store.append_pem(pem.bytes())!
	println(store.roots().len)
}
```
