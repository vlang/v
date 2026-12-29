module mbedtls

$if macos {
	fn test_macos_keychain_initializes_ssl_conn() ! {
		// Probe the native source directly even if the test runner overrides it.
		probe := probe_macos_keychain()
		assert probe.state == .available
		assert probe.path == 'macOS Keychain'
		assert probe.pem.starts_with('-----BEGIN CERTIFICATE-----\n')
		assert probe.pem.ends_with('-----END CERTIFICATE-----\n')
		mut conn := new_ssl_conn(
			validate:               true
			verify:                 probe.pem
			in_memory_verification: true
		)!
		conn.shutdown()!
	}
}
