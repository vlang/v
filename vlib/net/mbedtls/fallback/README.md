# Embedded CA fallback

`cacert.pem` is curl's maintained snapshot of Mozilla's trusted root store,
published at <https://curl.se/docs/caextract.html>. The snapshot date is
recorded in the bundle's own header (currently 2026-08-13).

This bundle is compiled in only when an application imports
`net.mbedtls.fallback` and calls `fallback.install()`. It is used only when the
OS provides no trust store at all; an existing empty or unreadable store is
never replaced with it.

## Updating the bundle

1. Download the latest `cacert.pem` from the URL above.
2. Replace this directory's `cacert.pem`, keeping curl's header (it records the
   snapshot date).
3. Run `v test vlib/net/mbedtls/fallback/` and `v test vlib/net/mbedtls/`.
4. Update the PR description of any follow-up with the new snapshot date.

Because `-prod` builds embed the bundle with `$embed_file`, every application
that installs the fallback must be rebuilt to pick up new roots. Development
builds read the file from disk at runtime and follow the file immediately.
