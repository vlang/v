module mcp

// test_serve_http_publish_does_not_race_with_wait_till_running checks that
// publishing the HTTP server from serve_http is visible to callers polling
// wait_till_running without a data race.
fn test_serve_http_publish_does_not_race_with_wait_till_running() {
	for _ in 0 .. 4 {
		mut server_value := new_server(name: 'race', version: '1.0.0')
		mut server := &server_value
		spawn server.serve_http('127.0.0.1:0')
		server.wait_till_running(max_retries: 500, retry_period_ms: 5)!
		assert !isnil(server.http_server)
		assert server.http_server.addr.starts_with('127.0.0.1:')
		server.close()
	}
}
