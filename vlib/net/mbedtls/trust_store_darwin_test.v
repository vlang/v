module mbedtls

$if macos {
	fn test_macos_keychain_probe_is_available() {
		probe := probe_system_ca_store()
		assert probe.state == .available
		assert probe.pem.contains('-----BEGIN CERTIFICATE-----')
	}

	fn test_macos_keychain_initializes_ssl_conn() {
		mut conn := new_ssl_conn(SSLConnectConfig{
			validate: true
		})!
		conn.shutdown()!
	}
}
