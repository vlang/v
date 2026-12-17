module mbedtls

import net
import os

fn test_probe_ca_candidates_distinguishes_absent_empty_unreadable_and_available() {
	dir := os.join_path(os.vtmp_dir(), 'trust_store_probe_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	absent := os.join_path(dir, 'absent.pem')
	empty := os.join_path(dir, 'empty.pem')
	os.write_file(empty, '')!
	nonempty := os.join_path(dir, 'nonempty.pem')
	pem := '-----BEGIN CERTIFICATE-----\nMIIB\n-----END CERTIFICATE-----\n'
	os.write_file(nonempty, pem)!
	unreadable := os.join_path(dir, 'a_directory')
	os.mkdir_all(unreadable)!

	assert probe_ca_candidates([absent]).state == .absent
	assert probe_ca_candidates([empty]).state == .empty
	assert probe_ca_candidates([unreadable]).state == .unreadable
	available := probe_ca_candidates([nonempty])
	assert available.state == .available
	assert available.pem == pem
	assert available.path == nonempty
}

fn test_probe_ca_candidates_stops_at_first_existing_candidate() {
	dir := os.join_path(os.vtmp_dir(), 'trust_store_order_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	absent := os.join_path(dir, 'absent.pem')
	empty := os.join_path(dir, 'empty.pem')
	os.write_file(empty, '')!
	nonempty := os.join_path(dir, 'nonempty.pem')
	os.write_file(nonempty, '-----BEGIN CERTIFICATE-----\nMIIB\n-----END CERTIFICATE-----\n')!

	// A missing path is skipped, but an existing empty one must not be
	// skipped in favour of a later, broader store.
	assert probe_ca_candidates([absent, empty, nonempty]).state == .empty
}

fn test_ssl_cert_file_is_authoritative() {
	dir := os.join_path(os.vtmp_dir(), 'trust_store_env_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	old := os.getenv('SSL_CERT_FILE')
	empty := os.join_path(dir, 'empty.pem')
	os.write_file(empty, '')!
	os.setenv('SSL_CERT_FILE', empty, true)
	defer {
		os.setenv('SSL_CERT_FILE', old, true)
	}
	// Even though well-known OS bundles may exist, the explicit override
	// decides, and its empty state is reported rather than skipped.
	assert probe_system_ca_store().state == .empty
	assert probe_system_ca_store().path == empty
}

fn test_missing_ssl_cert_file_override_never_uses_fallback() {
	old := os.getenv('SSL_CERT_FILE')
	old_fallback := fallback_ca_bundle()
	missing := os.join_path(os.vtmp_dir(), 'missing_ca_${os.getpid()}.pem')
	os.setenv('SSL_CERT_FILE', missing, true)
	set_fallback_ca_bundle('fallback-pem')
	defer {
		os.setenv('SSL_CERT_FILE', old, true)
		set_fallback_ca_bundle(old_fallback)
	}
	if store := default_ca_store() {
		assert false, 'a broken explicit override must not fall back, got ${store.source}'
	} else {
		assert err.code() == net.err_tls_certificate_invalid_code
		assert err.msg().contains(missing)
	}
}

fn test_fallback_can_be_installed_and_removed() {
	old := fallback_ca_bundle()
	defer {
		set_fallback_ca_bundle(old)
	}
	set_fallback_ca_bundle('fallback-pem')
	assert fallback_ca_bundle() == 'fallback-pem'
	set_fallback_ca_bundle('')
	assert fallback_ca_bundle() == ''
}

fn test_dangling_ca_symlink_is_unreadable() {
	$if !windows {
		dir := os.join_path(os.vtmp_dir(), 'trust_store_link_${os.getpid()}')
		os.mkdir_all(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		link := os.join_path(dir, 'ca.pem')
		os.symlink(os.join_path(dir, 'missing.pem'), link)!
		assert probe_ca_candidates([link]).state == .unreadable
	}
}

fn test_resolve_ca_store_prefers_the_os_store() {
	store := resolve_ca_store(CaStoreProbe{
		state: .available
		pem:   'system-pem'
	}, 'fallback-pem')!
	assert store.source == .system
	assert store.pem == 'system-pem'
}

fn test_resolve_ca_store_uses_fallback_only_when_os_store_is_absent() {
	store := resolve_ca_store(CaStoreProbe{
		state: .absent
	}, 'fallback-pem')!
	assert store.source == .fallback
	assert store.pem == 'fallback-pem'
}

fn test_resolve_ca_store_rejects_empty_os_store_even_with_fallback() {
	if _ := resolve_ca_store(CaStoreProbe{
		state: .empty
		path:  '/etc/ssl/certs/ca-certificates.crt'
	}, 'fallback-pem') {
		assert false, 'an empty OS store must not fall back to embedded roots'
	} else {
		assert err.code() == net.err_tls_certificate_invalid_code
		assert err.msg().contains('empty')
	}
}

fn test_resolve_ca_store_rejects_unreadable_os_store_even_with_fallback() {
	if _ := resolve_ca_store(CaStoreProbe{
		state: .unreadable
		path:  '/etc/ssl/certs/ca-certificates.crt'
	}, 'fallback-pem') {
		assert false, 'an unreadable OS store must not fall back to embedded roots'
	} else {
		assert err.code() == net.err_tls_certificate_invalid_code
		assert err.msg().contains('cannot be read')
	}
}

fn test_resolve_ca_store_fails_without_any_store() {
	if _ := resolve_ca_store(CaStoreProbe{
		state: .absent
	}, '') {
		assert false, 'expected a missing trust store to fail'
	} else {
		assert err.code() == net.err_tls_certificate_invalid_code
	}
}
