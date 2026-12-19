@[has_globals]
module mbedtls

import net
import os
import sync

// CaStoreState describes the outcome of looking for an OS-managed CA trust
// store. Only `absent` may be replaced by an application-installed fallback:
// an existing but empty or unreadable store is a deliberate (or broken)
// administrator configuration, and silently widening it with public roots
// would restore trust in CAs the administrator may have removed.
pub enum CaStoreState {
	absent
	empty
	unreadable
	available
}

// CaStoreProbe is the result of inspecting one OS trust-store location.
pub struct CaStoreProbe {
pub:
	state CaStoreState
	path  string
	pem   string
}

const system_ca_files = [
	'/etc/ssl/certs/ca-certificates.crt', // Debian, Ubuntu, Arch, Gentoo
	'/etc/pki/tls/certs/ca-bundle.crt', // Fedora, RHEL
	'/etc/ssl/ca-bundle.pem', // openSUSE
	'/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem', // CentOS, RHEL 7
	'/etc/ssl/cert.pem', // Alpine, macOS, OpenBSD, FreeBSD
	'/usr/local/etc/ssl/cert.pem', // FreeBSD with ca_root_nss
]

// probe_ca_candidates inspects `paths` in order and reports the first
// existing candidate. Missing candidates are skipped, but an existing empty
// or unreadable one stops the search: falling through to a later path (or to
// embedded roots) would silently replace a broken administrator-managed store
// with a broader trust set.
pub fn probe_ca_candidates(paths []string) CaStoreProbe {
	for path in paths {
		if !os.exists(path) {
			if os.is_link(path) {
				// A dangling symlink is a broken store entry an
				// administrator left behind, not an absent one.
				return CaStoreProbe{
					state: .unreadable
					path:  path
				}
			}
			continue
		}
		content := os.read_file(path) or {
			return CaStoreProbe{
				state: .unreadable
				path:  path
			}
		}
		if content.trim_space() == '' {
			return CaStoreProbe{
				state: .empty
				path:  path
			}
		}
		return CaStoreProbe{
			state: .available
			path:  path
			pem:   content
		}
	}
	return CaStoreProbe{
		state: .absent
	}
}

// probe_system_ca_store probes $SSL_CERT_FILE when it is set and otherwise
// the OS-managed trust store: on macOS the Keychain, elsewhere the
// well-known OS CA bundle paths. The environment override is
// authoritative: a path it names that does not exist is reported as
// unreadable, never skipped in favour of another store or embedded roots.
pub fn probe_system_ca_store() CaStoreProbe {
	env_file := os.getenv('SSL_CERT_FILE')
	if env_file != '' {
		probe := probe_ca_candidates([env_file])
		if probe.state == .absent {
			return CaStoreProbe{
				state: .unreadable
				path:  env_file
			}
		}
		return probe
	}
	$if macos {
		probe := probe_macos_keychain()
		if probe.state != .absent {
			return probe
		}
	}
	return probe_ca_candidates(system_ca_files)
}

__global (
	fallback_ca_pem string
	fallback_ca_mu  = sync.new_mutex()
)

// set_fallback_ca_bundle installs an application-provided CA bundle that is
// used only when the OS has no trust store at all. It is called by
// net.mbedtls.fallback.install(); an empty string removes the fallback.
pub fn set_fallback_ca_bundle(pem string) {
	fallback_ca_mu.lock()
	fallback_ca_pem = pem
	fallback_ca_mu.unlock()
}

fn fallback_ca_bundle() string {
	mut pem := ''
	fallback_ca_mu.lock()
	pem = fallback_ca_pem
	fallback_ca_mu.unlock()
	return pem
}

// CaTrustSource records which trust store a client ended up using.
pub enum CaTrustSource {
	system
	fallback
}

// CaTrustStore is the CA bundle selected for a client and its origin.
pub struct CaTrustStore {
pub:
	pem    string
	source CaTrustSource
}

// resolve_ca_store applies the trust-store policy to a probe result:
// - an available OS store always wins, even when a fallback is installed;
// - an absent OS store may use the application fallback, and otherwise fails;
// - an empty or unreadable OS store always fails, never falling back.
fn resolve_ca_store(probe CaStoreProbe, fallback_pem string) !CaTrustStore {
	match probe.state {
		.available {
			return CaTrustStore{
				pem:    probe.pem
				source: .system
			}
		}
		.absent {
			if fallback_pem != '' {
				return CaTrustStore{
					pem:    fallback_pem
					source: .fallback
				}
			}
			return error_with_code('net.mbedtls: no OS CA trust store found; pass an explicit CA bundle, set SSL_CERT_FILE, or install the opt-in net.mbedtls.fallback',
				net.err_tls_certificate_invalid_code)
		}
		.empty {
			return error_with_code('net.mbedtls: OS CA trust store ${probe.path} exists but is empty; refusing to substitute embedded public roots',
				net.err_tls_certificate_invalid_code)
		}
		.unreadable {
			return error_with_code('net.mbedtls: OS CA trust store ${probe.path} exists but cannot be read; refusing to substitute embedded public roots',
				net.err_tls_certificate_invalid_code)
		}
	}
}

// default_ca_store resolves the trust anchors for a client that did not
// supply its own CA bundle: the OS trust store first, an application-installed
// fallback only when the OS has none.
pub fn default_ca_store() !CaTrustStore {
	return resolve_ca_store(probe_system_ca_store(), fallback_ca_bundle())
}
