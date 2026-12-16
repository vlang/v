// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module s3

fn test_validate_bucket_name_accepts_valid() {
	validate_bucket_name('my-bucket') or { assert false, 'should pass' }
	validate_bucket_name('a.b.c') or { assert false, 'should pass' }
	validate_bucket_name('abc') or { assert false, 'should pass' }
	validate_bucket_name('a' + 'b'.repeat(61) + 'c') or { assert false, 'should pass' }
}

fn test_validate_bucket_name_rejects_invalid() {
	if _ := validate_bucket_name('Bad-UPPER') {
		assert false, 'uppercase must be rejected'
	}
	if _ := validate_bucket_name('ab') {
		assert false, 'shorter than 3 chars must be rejected'
	}
	if _ := validate_bucket_name('-leading-hyphen') {
		assert false, 'leading hyphen must be rejected'
	}
	if _ := validate_bucket_name('trailing-hyphen-') {
		assert false, 'trailing hyphen must be rejected'
	}
	if _ := validate_bucket_name('192.168.0.1') {
		assert false, 'IPv4-shaped name must be rejected'
	}
	if _ := validate_bucket_name('a..b') {
		assert false, 'consecutive dots must be rejected'
	}
	if _ := validate_bucket_name('a.-b') {
		assert false, 'adjacent dot/hyphen must be rejected'
	}
	if _ := validate_bucket_name('a-.b') {
		assert false, 'adjacent hyphen/dot must be rejected'
	}
	if _ := validate_bucket_name('') {
		assert false, 'empty name must be rejected'
	}
	long := 'a'.repeat(64)
	if _ := validate_bucket_name(long) {
		assert false, 'longer than 63 chars must be rejected'
	}
}

fn test_parse_s3_url_full() {
	bucket, key := parse_s3_url('s3://my-bucket/path/to/key.txt') or { panic(err) }
	assert bucket == 'my-bucket'
	assert key == 'path/to/key.txt'
}

fn test_parse_s3_url_only_key() {
	bucket, key := parse_s3_url('s3://standalone-key') or { panic(err) }
	assert bucket == ''
	assert key == 'standalone-key'
}

fn test_parse_s3_url_rejects_other_schemes() {
	if _, _ := parse_s3_url('https://example.com/x') {
		assert false, 'should have errored'
	}
	if _, _ := parse_s3_url('http://x') {
		assert false, 'should have errored'
	}
	if _, _ := parse_s3_url('') {
		assert false, 'should have errored'
	}
}

fn test_parse_s3_url_rejects_empty_key() {
	if _, _ := parse_s3_url('s3://my-bucket/') {
		assert false, 'should have errored'
	}
	if _, _ := parse_s3_url('s3://') {
		assert false, 'should have errored'
	}
}

fn test_redact_url_strips_query() {
	assert redact_url('https://x.y/path?X-Amz-Signature=abc') == 'https://x.y/path?<redacted>'
	assert redact_url('https://x.y/path') == 'https://x.y/path'
}

fn test_fetch_rejects_non_s3_scheme() {
	if _ := fetch('https://example.com/x') {
		assert false
	}
	if _ := fetch('http://example.com/x') {
		assert false
	}
	if _ := fetch('file:///etc/passwd') {
		assert false
	}
}

fn test_fetch_rejects_post_method() {
	// POST is not part of the s3.fetch contract: object writes use PUT,
	// and POST in S3 is reserved for multipart-control endpoints which
	// take an XML body that fetch does not generate. Reject explicitly
	// rather than silently rewriting to PUT.
	if _ := fetch('s3://my-bucket/key.txt', method: .post, body: 'x'.bytes()) {
		assert false, 'POST should be rejected'
	}
}

fn test_build_object_path_preserves_leading_and_trailing_slashes() {
	creds := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		bucket:            'b'
	}
	// S3 keys are byte-exact: `folder/`, `/x` and `a//b` must round-trip
	// untouched (only percent-encoded). Stripping slashes would address a
	// different object than requested.
	assert build_object_path(creds, '', 'folder/')! == '/b/folder/'
	assert build_object_path(creds, '', '/x')! == '/b//x'
	assert build_object_path(creds, '', 'a//b')! == '/b/a//b'
	assert build_object_path(creds, '', 'plain.txt')! == '/b/plain.txt'
}
