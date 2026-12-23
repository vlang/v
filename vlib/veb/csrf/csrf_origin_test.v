module csrf

import net.http
import veb

const test_host = 'example.com'

fn origin_ctx(origin string, referer string) veb.Context {
	mut req := http.Request{
		method: .post
	}
	if origin != '' {
		req.add_header(.origin, origin)
	}
	if referer != '' {
		req.add_header(.referer, referer)
	}
	return veb.Context{
		req: req
	}
}

fn test_origin_and_referer_both_required_by_default() {
	config := CsrfConfig{
		allowed_hosts: [test_host]
	}
	assert config.check_origin_and_referer
	assert check_origin_and_referer(origin_ctx('http://${test_host}', 'http://${test_host}/a'),
		&config)
	// A missing header is still rejected when both are required.
	assert !check_origin_and_referer(origin_ctx('http://${test_host}', ''), &config)
	assert !check_origin_and_referer(origin_ctx('', 'http://${test_host}/a'), &config)
	assert !check_origin_and_referer(origin_ctx('', ''), &config)
	assert !check_origin_and_referer(origin_ctx('http://${test_host}', 'http://evil.com/a'),
		&config)
}

fn test_one_valid_header_is_enough_when_not_both_required() {
	config := CsrfConfig{
		allowed_hosts:            [test_host]
		check_origin_and_referer: false
	}
	// One valid header plus a missing other header is accepted.
	assert check_origin_and_referer(origin_ctx('http://${test_host}', ''), &config)
	assert check_origin_and_referer(origin_ctx('', 'http://${test_host}/a'), &config)
	assert check_origin_and_referer(origin_ctx('http://evil.com', 'http://${test_host}/a'),
		&config)
	// No valid header is still rejected.
	assert !check_origin_and_referer(origin_ctx('', ''), &config)
	assert !check_origin_and_referer(origin_ctx('http://evil.com', ''), &config)
	assert !check_origin_and_referer(origin_ctx('http://${test_host}.evil.com', ''), &config)
}

fn test_generate_nonce_length_and_charset() {
	assert generate_nonce(0) == ''
	assert generate_nonce(-3) == ''
	for length in [1, 16, 64, 300] {
		nonce := generate_nonce(length)
		assert nonce.len == length
		for c in nonce {
			assert nonce_charset.contains_u8(c)
		}
	}
	// Two long nonces from the OS random source are not equal.
	assert generate_nonce(64) != generate_nonce(64)
}
