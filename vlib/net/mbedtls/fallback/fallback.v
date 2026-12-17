// The embedded bundle is curl's cacert.pem, a maintained snapshot of
// Mozilla's trusted root store: https://curl.se/docs/caextract.html
// (188,900 bytes, the exact bundle reviewed in vlang/v#28406). In `-prod`
// builds it is embedded in the executable, so refreshing it requires
// rebuilding every binary that imports this module; development builds follow
// V's standard `$embed_file` behavior and load it from the source path at
// runtime. Only applications that import this module pay that size cost; an
// ordinary `import net.http` binary contains no CA blob.
module fallback

import net.mbedtls

const ca_bundle_pem = $embed_file('cacert.pem').to_string()

// install makes the embedded Mozilla CA snapshot available as a last-resort
// trust store. It is used only when the OS provides no trust store at all:
// an existing but empty or unreadable OS store is never replaced with it.
pub fn install() {
	mbedtls.set_fallback_ca_bundle(ca_bundle_pem)
}

// uninstall removes a previously installed fallback bundle.
pub fn uninstall() {
	mbedtls.set_fallback_ca_bundle('')
}

// bundle_pem returns the embedded CA bundle, for diagnostics and tests.
pub fn bundle_pem() string {
	return ca_bundle_pem
}
