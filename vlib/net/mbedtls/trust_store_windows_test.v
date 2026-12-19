module mbedtls

fn test_windows_root_store_probe_is_available() {
	probe := probe_native_ca_store()
	assert probe.state == .available
	assert probe.path == 'windows:ROOT'
	assert probe.pem.len > 0
	assert probe.pem.contains('-----BEGIN CERTIFICATE-----')
	assert probe.pem.contains('-----END CERTIFICATE-----')
}

// At least one certificate of the ROOT store must be a valid X.509
// certificate that mbedTLS accepts. Each PEM block is parsed on its own with
// in-memory verification, without dialing anything: the store as a whole may
// contain a certificate mbedTLS rejects, but the PEM this probe produces must
// contain usable anchors.
fn test_at_least_one_windows_root_certificate_parses() {
	probe := probe_native_ca_store()
	assert probe.state == .available
	begin := '-----BEGIN CERTIFICATE-----'
	end := '-----END CERTIFICATE-----'
	mut rest := probe.pem
	mut blocks := 0
	mut parsed := 0
	for {
		start := rest.index(begin) or { break }
		stop := rest[start + begin.len..].index(end) or { break }
		block_end := start + begin.len + stop + end.len
		block := rest[start..block_end]
		rest = rest[block_end..]
		blocks++
		mut conn := new_ssl_conn(validate: true, verify: block, in_memory_verification: true) or {
			continue
		}
		conn.shutdown()!
		parsed++
	}
	assert blocks > 0
	assert parsed > 0
}
