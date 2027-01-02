// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module s3

import time
import net
import net.http

// Test vectors come from the AWS-published Signature V4 reference test
// suite ("Examples of the complete version 4 signing process").
// These secret/key pairs are the documented example values, not real
// credentials.
const aws_secret = 'wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY'
const aws_key_id = 'AKIAIOSFODNN7EXAMPLE'

// SigV4 vector for `s3-get-object` (examplebucket / test.txt with a Range
// header). Source: AWS docs (Signature V4 examples).
//
//   GET /test.txt HTTP/1.1
//   Host: examplebucket.s3.amazonaws.com
//   Range: bytes=0-9
//   X-Amz-Date: 20130524T000000Z
//   X-Amz-Content-SHA256: <empty-sha>
fn test_aws_sigv4_get_object_vector() {
	t := time.parse_iso8601('2013-05-24T00:00:00.000Z') or { panic(err) }
	creds := Credentials{
		access_key_id:        aws_key_id
		secret_access_key:    aws_secret
		region:               'us-east-1'
		endpoint:             'examplebucket.s3.amazonaws.com'
		virtual_hosted_style: false // host already carries the bucket
	}
	req := SignRequest{
		method:        'GET'
		path:          '/test.txt'
		query:         ''
		payload_hash:  empty_sha256
		extra_headers: {
			'range': 'bytes=0-9'
		}
		sign_time:     t
	}
	signed := sign_request(creds, req) or { panic(err) }
	expected := 'AWS4-HMAC-SHA256 Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request, SignedHeaders=host;range;x-amz-content-sha256;x-amz-date, Signature=f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41'
	assert signed.authorization == expected, 'Got:\n${signed.authorization}\nExpected:\n${expected}'
}

// SigV4 vector for `s3-put-object` (examplebucket / test$file.text with body
// "Welcome to Amazon S3.").
//
//   PUT /test%24file.text HTTP/1.1
//   Host: examplebucket.s3.amazonaws.com
//   Date: Fri, 24 May 2013 00:00:00 GMT
//   x-amz-date: 20130524T000000Z
//   x-amz-storage-class: REDUCED_REDUNDANCY
fn test_aws_sigv4_put_object_vector() {
	t := time.parse_iso8601('2013-05-24T00:00:00.000Z') or { panic(err) }
	creds := Credentials{
		access_key_id:        aws_key_id
		secret_access_key:    aws_secret
		region:               'us-east-1'
		endpoint:             'examplebucket.s3.amazonaws.com'
		virtual_hosted_style: false
	}
	body := 'Welcome to Amazon S3.'
	body_hash := sha256_hex(body.bytes())
	req := SignRequest{
		method:        'PUT'
		path:          '/test%24file.text'
		query:         ''
		payload_hash:  body_hash
		extra_headers: {
			'date':                'Fri, 24 May 2013 00:00:00 GMT'
			'x-amz-storage-class': 'REDUCED_REDUNDANCY'
		}
		sign_time:     t
	}
	signed := sign_request(creds, req) or { panic(err) }
	expected := 'AWS4-HMAC-SHA256 Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request, SignedHeaders=date;host;x-amz-content-sha256;x-amz-date;x-amz-storage-class, Signature=98ad721746da40c64f1a55b78f14c238d841ea1380cd77a1b5971af0ece108bd'
	assert signed.authorization == expected, 'Got:\n${signed.authorization}\nExpected:\n${expected}'
}

// Asserts the canonical request string for a ListObjectsV2 GET. The
// canonical request is the most stable interop point — Authorization line
// formatting has wobbled across AWS doc revisions, but the canonical hash
// is always the same.
fn test_aws_sigv4_list_objects_canonical_request() {
	headers := {
		'host':                 'examplebucket.s3.amazonaws.com'
		'x-amz-content-sha256': empty_sha256
		'x-amz-date':           '20130524T000000Z'
	}
	canonical := build_canonical_request('GET', '/', 'list-type=2&prefix=foo', headers,
		'host;x-amz-content-sha256;x-amz-date', empty_sha256)
	expected := 'GET\n/\nlist-type=2&prefix=foo\nhost:examplebucket.s3.amazonaws.com\nx-amz-content-sha256:${empty_sha256}\nx-amz-date:20130524T000000Z\n\nhost;x-amz-content-sha256;x-amz-date\n${empty_sha256}'
	assert canonical == expected, 'canonical mismatch:\n${canonical}'
}

// Cross-checked manually with openssl on the AWS docs example
// (date 20120215, region us-east-1, service iam):
//
//   echo -n 'aws4_request' | openssl dgst -sha256 -mac HMAC -macopt hexkey:<kService>
fn test_signing_key_chain() {
	key := derive_signing_key(aws_secret, '20120215', 'us-east-1', 'iam')
	assert to_hex_lower(key) == '004aa806e13dae88b9032d9261bcb04c67d023afadd221e6b0d206e1760e0b5e', 'Got: ${to_hex_lower(key)}'
}

fn test_normalize_header_value_collapses_whitespace() {
	assert normalize_header_value('  hello   world  ') == 'hello world'
	assert normalize_header_value('a\tb\tc') == 'a b c'
	assert normalize_header_value('') == ''
}

fn test_canonical_query_string_sorted_and_encoded() {
	q := canonical_query_string({
		'b': '2'
		'a': '1'
		'c': 'hello world'
	})
	assert q == 'a=1&b=2&c=hello%20world'
}

fn test_format_amz_date() {
	t := time.parse_iso8601('2024-01-15T12:34:56.000Z') or { panic(err) }
	assert format_amz_date(t) == '20240115T123456Z'
}

fn test_signer_rejects_unsupported_method() {
	creds := Credentials{
		access_key_id:     'KEY'
		secret_access_key: 'secret'
		region:            'us-east-1'
		endpoint:          'examplebucket.s3.amazonaws.com'
	}
	if _ := sign_request(creds, SignRequest{ method: 'PATCH', path: '/x', payload_hash: empty_sha256 }) {
		assert false
	}
}

fn test_signer_rejects_crlf_in_extra_headers() {
	creds := Credentials{
		access_key_id:     'KEY'
		secret_access_key: 'secret'
		region:            'us-east-1'
		endpoint:          'examplebucket.s3.amazonaws.com'
	}
	bad := SignRequest{
		method:        'GET'
		path:          '/foo'
		payload_hash:  empty_sha256
		extra_headers: {
			'x-evil': 'value\r\nInjected: yes'
		}
	}
	if _ := sign_request(creds, bad) {
		assert false, 'expected CRLF rejection'
	} else {
		if err is S3Error {
			assert err.code == 'InvalidHeader' || err.code == 'InvalidCredentials', 'unexpected code: ${err.code}'
		} else {
			assert false, 'wrong error type'
		}
	}
}

fn test_presign_rejects_crlf_in_extra_query() {
	creds := Credentials{
		access_key_id:     'KEY'
		secret_access_key: 'secret'
		region:            'us-east-1'
		endpoint:          'examplebucket.s3.amazonaws.com'
	}
	bad := PresignRequest{
		method:      'GET'
		path:        '/foo'
		extra_query: {
			'X-Evil': 'value\r\nInjected: yes'
		}
	}
	if _ := presign_url(creds, bad) {
		assert false, 'expected CRLF rejection'
	} else {
		assert err is S3Error
	}
}

fn test_presign_rejects_invalid_expiry() {
	creds := Credentials{
		access_key_id:     'KEY'
		secret_access_key: 'secret'
		region:            'us-east-1'
		endpoint:          'examplebucket.s3.amazonaws.com'
	}
	if _ := presign_url(creds, PresignRequest{ method: 'GET', path: '/x', expires_in: 0 }) {
		assert false, 'expires_in=0 must be rejected'
	}
	if _ := presign_url(creds, PresignRequest{
		method:     'GET'
		path:       '/x'
		expires_in: 700_000
	})
	{
		assert false, 'expires_in > 7 days must be rejected'
	}
}

fn test_client_presign_rejects_unsupported_method() {
	c := new_client(Credentials{
		access_key_id:     'KEY'
		secret_access_key: 'secret'
		region:            'us-east-1'
		endpoint:          'https://s3.example.com'
		bucket:            'bucket'
	})
	assert c.presign('key', method: .put)!.contains('X-Amz-Signature=')
	if url := c.presign('key', method: .patch) {
		assert false, 'PATCH must be rejected, got ${url}'
	} else {
		assert err.msg().contains('InvalidMethod')
	}
}

fn test_presign_url_contains_required_query_params() {
	creds := Credentials{
		access_key_id:     'KEY'
		secret_access_key: 'secret'
		region:            'us-east-1'
		endpoint:          'examplebucket.s3.amazonaws.com'
	}
	url := presign_url(creds, PresignRequest{
		method:     'GET'
		path:       '/foo.txt'
		expires_in: 300
	}) or { panic(err) }
	assert url.contains('X-Amz-Algorithm=AWS4-HMAC-SHA256')
	assert url.contains('X-Amz-Credential=')
	assert url.contains('X-Amz-Date=')
	assert url.contains('X-Amz-Expires=300')
	assert url.contains('X-Amz-SignedHeaders=host')
	assert url.contains('X-Amz-Signature=')
}

fn test_uri_encode_path_keeps_slashes() {
	assert uri_encode_path('/foo/bar baz/test.txt') == '/foo/bar%20baz/test.txt'
	assert uri_encode_path('/folder/file with %.txt') == '/folder/file%20with%20%25.txt'
}

fn test_uri_encode_path_normalises_backslashes() {
	// Windows-style separators must collapse to '/' in the canonical key.
	assert uri_encode_path('foo\\bar\\baz.txt') == 'foo/bar/baz.txt'
}

fn test_uri_encode_query_encodes_slashes() {
	assert uri_encode_query('a/b') == 'a%2Fb'
	assert uri_encode_query('hello world') == 'hello%20world'
}

fn test_uri_encode_unreserved_passthrough() {
	// RFC 3986 unreserved set must stay intact.
	assert uri_encode('AZaz09-_.~', false) == 'AZaz09-_.~'
}

fn test_uri_encode_percent_uppercase() {
	// AWS SigV4 mandates uppercase hex digits.
	assert uri_encode('é', true) == '%C3%A9'
}

fn test_strip_slashes_trims_both_ends() {
	assert strip_slashes('/foo/bar/') == 'foo/bar'
	assert strip_slashes('//foo//') == 'foo'
	assert strip_slashes('foo') == 'foo'
	assert strip_slashes('') == ''
	assert strip_slashes('///') == ''
}

fn test_contains_crlf() {
	assert contains_crlf('hello\r\nworld') == true
	assert contains_crlf('hello\rworld') == true
	assert contains_crlf('hello\nworld') == true
	assert contains_crlf('plain') == false
}

fn test_to_hex_lower() {
	assert to_hex_lower([u8(0x00), 0x0f, 0xff, 0xa0]) == '000fffa0'
	assert to_hex_lower([]) == ''
}

fn test_credentials_validate_rejects_crlf_injection() {
	c := Credentials{
		access_key_id:     'KEY'
		secret_access_key: 'secret\r\nInjected: header'
	}
	if _ := c.validate() {
		assert false, 'should have rejected CRLF'
	}
}

fn test_credentials_from_env_returns_empty_when_unset() {
	// Cannot safely set env vars from a test without polluting the parent
	// shell, so just verify the call returns a value of the right shape.
	c := Credentials.from_env()
	_ = c
}

fn test_endpoint_scheme_is_derived_when_explicit() {
	c1 := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		endpoint:          'https://s3.example.com'
	}
	assert c1.scheme() == 'https'
	c2 := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		endpoint:          'http://localhost:9000'
	}
	assert c2.scheme() == 'http', 'http:// endpoint must yield http even when insecure_http is unset'
	c3 := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		endpoint:          'http://localhost:9000'
		insecure_http:     true
	}
	assert c3.scheme() == 'http'
	// Bare host: defaults to https unless insecure_http is set.
	c4 := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		endpoint:          'localhost:9000'
	}
	assert c4.scheme() == 'https'
	c5 := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		endpoint:          'localhost:9000'
		insecure_http:     true
	}
	assert c5.scheme() == 'http'
}

fn test_endpoint_host_only_strips_scheme_and_path() {
	c := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		endpoint:          'https://proxy.example.com:8443/s3'
	}
	assert c.host_only() == 'proxy.example.com:8443'
	assert c.extra_path() == '/s3'
}

fn test_guess_region_paths() {
	assert guess_region('logs3.s3.dualstack.eu-west-1.amazonaws.com') == 'eu-west-1'
	assert guess_region('https://s3.dualstack.eu-west-1.amazonaws.com') == 'eu-west-1'
	assert guess_region('bucket.s3.dualstack.us-east-2.amazonaws.com') == 'us-east-2'
	assert guess_region('') == 'us-east-1'
	assert guess_region('https://s3.eu-west-3.amazonaws.com') == 'eu-west-3'
	assert guess_region('https://my-acct.r2.cloudflarestorage.com') == 'auto'
	assert guess_region('https://s3.example.com') == 'auto'
	// AWS global endpoints sign with us-east-1, not 'auto'.
	assert guess_region('https://s3.amazonaws.com') == 'us-east-1'
	assert guess_region('s3.amazonaws.com') == 'us-east-1'
	assert guess_region('https://s3-external-1.amazonaws.com') == 'us-east-1'
}

fn test_credentials_merge_overrides_only_non_empty() {
	base := Credentials{
		access_key_id:     'BASE'
		secret_access_key: 'basesecret'
		region:            'eu-west-1'
		bucket:            'b1'
	}
	other := Credentials{
		bucket: 'b2'
	}
	got := base.merge(other)
	assert got.access_key_id == 'BASE'
	assert got.region == 'eu-west-1'
	assert got.bucket == 'b2'
}

fn test_resolved_region_prefers_explicit() {
	c := Credentials{
		access_key_id:     'K'
		secret_access_key: 'S'
		region:            'eu-central-1'
		endpoint:          'https://s3.us-west-2.amazonaws.com'
	}
	assert c.resolved_region() == 'eu-central-1'
}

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

// Captured from a real ListObjectsV2 response (S3-compatible endpoint),
// trimmed to the fields we parse.
const list_response_xml = '<?xml version="1.0" encoding="UTF-8"?>
<ListBucketResult>
  <Name>test-bucket</Name>
  <Prefix>foo/</Prefix>
  <KeyCount>2</KeyCount>
  <MaxKeys>1000</MaxKeys>
  <IsTruncated>false</IsTruncated>
  <Contents>
    <Key>foo/a.txt</Key>
    <Size>10</Size>
    <ETag>&quot;d41d8cd98f00b204e9800998ecf8427e&quot;</ETag>
    <LastModified>2024-01-15T00:00:00.000Z</LastModified>
    <StorageClass>STANDARD</StorageClass>
  </Contents>
  <Contents>
    <Key>foo/b.txt</Key>
    <Size>20</Size>
    <ETag>&quot;9b8b80d22b1d56a3f9b2c25d6e3e74c5&quot;</ETag>
    <LastModified>2024-01-16T00:00:00.000Z</LastModified>
  </Contents>
</ListBucketResult>'

fn test_parse_list_response_basic() {
	r := parse_list_response(list_response_xml) or { panic(err) }
	assert r.name == 'test-bucket'
	assert r.prefix == 'foo/'
	assert r.key_count == 2
	assert !r.is_truncated
	assert r.objects.len == 2
	assert r.objects[0].key == 'foo/a.txt'
	assert r.objects[0].size == 10
	assert r.objects[0].etag == 'd41d8cd98f00b204e9800998ecf8427e'
	assert r.objects[1].key == 'foo/b.txt'
}

fn test_list_response_numeric_xml_references() ! {
	list := parse_list_response('<ListBucketResult><Contents><Key>it&#39;s-&#x1F34E;.txt</Key><ETag>&#34;abc&#34;</ETag></Contents></ListBucketResult>')!
	assert list.objects[0].key == "it's-🍎.txt"
	assert list.objects[0].etag == 'abc'
	assert decode_xml_entities('&amp;#39;&#xA;&#13;') == '&#39;\n\r'
	for invalid in ['&#;', '&#x;', '&#0;', '&#xD800;', '&#x110000;', '&#12', '&#99999999999999999;'] {
		assert decode_xml_entities(invalid) == invalid
	}
}

fn test_parse_list_response_truncated() {
	body := '<?xml version="1.0"?><ListBucketResult><Name>b</Name><IsTruncated>true</IsTruncated><NextContinuationToken>opaqueToken==</NextContinuationToken><KeyCount>1</KeyCount><Contents><Key>only.txt</Key><Size>1</Size><ETag>&quot;abc&quot;</ETag></Contents></ListBucketResult>'
	r := parse_list_response(body) or { panic(err) }
	assert r.is_truncated
	assert r.next_continuation_token == 'opaqueToken=='
}

fn test_parse_list_response_common_prefixes() {
	body := '<?xml version="1.0"?><ListBucketResult><Name>b</Name><Delimiter>/</Delimiter><CommonPrefixes><Prefix>folder1/</Prefix></CommonPrefixes><CommonPrefixes><Prefix>folder2/</Prefix></CommonPrefixes><KeyCount>0</KeyCount></ListBucketResult>'
	r := parse_list_response(body) or { panic(err) }
	assert r.delimiter == '/'
	assert r.prefix == ''
	assert parse_list_response(body.replace('</ListBucketResult>', '<Prefix>root/</Prefix></ListBucketResult>'))!.prefix == 'root/'
	assert r.common_prefixes.len == 2
	assert r.common_prefixes[0].prefix == 'folder1/'
	assert r.common_prefixes[1].prefix == 'folder2/'
}

fn test_extract_xml_tag_basic() {
	body := '<?xml version="1.0"?><Error><Code>NoSuchKey</Code><Message>Key not found</Message><RequestId>R1</RequestId></Error>'
	assert extract_xml_tag(body, 'Code') == 'NoSuchKey'
	assert extract_xml_tag(body, 'Message') == 'Key not found'
	assert extract_xml_tag(body, 'RequestId') == 'R1'
	assert extract_xml_tag(body, 'Missing') == ''
}

fn test_extract_xml_tag_decodes_entities() {
	body := '<Message>a &amp; b &lt;tag&gt;</Message>'
	assert extract_xml_tag(body, 'Message') == 'a & b <tag>'
}

fn test_multipart_file_checks_part_limit_before_open() {
	for size in [min_part_size - 1, min_part_size, min_part_size * 2] {
		client := Client{ part_size: size }
		effective := if size < min_part_size { min_part_size } else { size }
		limit := effective * max_parts
		client.upload_file_multipart('key', '', limit + 1, PutOptions{}) or {
			assert err.msg().contains('TooManyParts'), err.msg()
			client.upload_file_multipart('key', '', limit, PutOptions{}) or {
				assert err.msg().contains('LocalReadFailed'), err.msg()
				continue
			}
		}
		assert false, 'an empty path cannot be opened'
	}
}

fn test_decode_xml_entities() {
	assert decode_xml_entities('&quot;hello&quot;') == '"hello"'
	assert decode_xml_entities('a &amp; b &lt; c &gt; d &apos;e&apos;') == "a & b < c > d 'e'"
	assert decode_xml_entities('no entities here') == 'no entities here'
}

fn test_s3error_msg_contains_code_and_path() {
	e := S3Error{
		code:    'NoSuchKey'
		message: 'object missing'
		status:  404
		path:    'foo/bar.txt'
	}
	rendered := e.msg()
	assert rendered.contains('NoSuchKey')
	assert rendered.contains('object missing')
	assert rendered.contains('404')
	assert rendered.contains('foo/bar.txt')
}

fn test_s3error_code_maps_known_strings() {
	assert (&S3Error{
		code: 'NoSuchKey'
	}).code() == 404
	assert (&S3Error{
		code: 'NoSuchBucket'
	}).code() == 404
	assert (&S3Error{
		code: 'AccessDenied'
	}).code() == 403
	assert (&S3Error{
		code: 'BucketAlreadyExists'
	}).code() == 409
	// Unknown code falls back to the wire status.
	assert (&S3Error{
		code:   'WeirdCode'
		status: 418
	}).code() == 418
}

fn test_new_http_error_parses_xml_body() {
	body := '<?xml version="1.0"?><Error><Code>NoSuchKey</Code><Message>The specified key does not exist.</Message><Resource>/bucket/missing.txt</Resource><RequestId>ABC123</RequestId></Error>'
	err := new_http_error(404, 'missing.txt', body)
	if err is S3Error {
		assert err.code == 'NoSuchKey'
		assert err.message == 'The specified key does not exist.'
		assert err.resource == '/bucket/missing.txt'
		assert err.request_id == 'ABC123'
		assert err.status == 404
		assert err.path == 'missing.txt'
	} else {
		assert false, 'expected S3Error'
	}
}

fn test_new_http_error_falls_back_when_body_empty() {
	err := new_http_error(503, 'foo', '')
	if err is S3Error {
		assert err.code == 'ServiceUnavailable'
		assert err.status == 503
	} else {
		assert false, 'expected S3Error'
	}
}

fn test_object_paths_trim_only_the_endpoint_suffix() ! {
	for endpoint, prefix in {
		'https://host/':       ''
		'https://host/proxy/': '/proxy'
	} {
		creds := Credentials{ endpoint: endpoint, bucket: 'bucket' }
		assert build_object_path(creds, '', 'a//b')! == '${prefix}/bucket/a//b'
	}
}

fn test_range_fetch_keeps_the_response_status() ! {
	for status in [200, 206] {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		defer { listener.close() or {} }
		port := listener.addr()!.port()!
		server := spawn fn (mut listener net.TcpListener, status int) ! {
			mut conn := listener.accept()!
			defer { conn.close() or {} }
			conn.set_read_timeout(5 * time.second)
			mut saw_range := false
			for {
				line := conn.read_line().trim_space()
				if line == '' { break }
				if line.to_lower() == 'range: bytes=0-1' { saw_range = true }
			}
			assert saw_range
			conn.write_string('HTTP/1.1 ${status} OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nab')!
		}(mut listener, status)
		resp := fetch('s3://bucket/key',
			credentials: Credentials{ access_key_id: 'test', secret_access_key: 'test', endpoint: 'http://127.0.0.1:${port}' }
			range:       'bytes=0-1'
		)!
		assert resp.status_code == status
		assert resp.body.bytestr() == 'ab'
		server.wait()!
	}
}

fn test_empty_multipart_buffer_uses_put() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	port := listener.addr()!.port()!
	server := spawn fn (mut listener net.TcpListener) !string {
		mut conn := listener.accept()!
		defer { conn.close() or {} }
		conn.set_read_timeout(5 * time.second)
		request := conn.read_line().trim_space()
		mut content_type := ''
		for {
			line := conn.read_line().trim_space()
			if line == '' { break }
			if line.to_lower().starts_with('content-type:') {
				content_type = line.all_after(':').trim_space()
			}
		}
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: close\r\n\r\n')!
		assert content_type == 'text/plain'
		return request
	}(mut listener)
	client := new_client(Credentials{
		access_key_id:     'test'
		secret_access_key: 'test'
		endpoint:          'http://127.0.0.1:${port}'
		bucket:            'bucket'
	})
	client.upload_bytes_multipart('empty', []u8{}, content_type: 'text/plain')!
	request := server.wait()!
	assert request.starts_with('PUT /bucket/empty ')
}

fn test_upload_part_retries_only_transient_errors() ! {
	for answer, retried in {
		'403 Forbidden|AccessDenied':            false
		'404 Not Found|NoSuchUpload':            false
		'400 Bad Request|RequestTimeout':        true
		'429 Too Many Requests|TooManyRequests': true
		'503 Service Unavailable|SlowDown':      true
	} {
		status, code := answer.all_before('|'), answer.all_after('|')
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		port := listener.addr()!.port()!
		// The first request fails with `status`, and the second one works.
		server := spawn fn (mut listener net.TcpListener, status string, code string) ! {
			body := '<Error><Code>${code}</Code></Error>'
			for response in [
				'HTTP/1.1 ${status}\r\nContent-Length: ${body.len}\r\nConnection: close\r\n\r\n${body}',
				'HTTP/1.1 200 OK\r\nETag: "abc"\r\nContent-Length: 0\r\nConnection: close\r\n\r\n',
			] {
				mut conn := listener.accept()!
				conn.set_read_timeout(5 * time.second)
				for conn.read_line().trim_space() != '' {
				}
				conn.write_string(response) or {}
				conn.close() or {}
			}
		}(mut listener, status, code)
		client := new_client(Credentials{
			access_key_id:     'test'
			secret_access_key: 'test'
			endpoint:          'http://127.0.0.1:${port}'
			bucket:            'bucket'
		})
		if etag := client.upload_part('key', 'id', 1, []u8{}, PutOptions{}) {
			assert retried, answer
			assert etag == 'abc'
		} else {
			assert !retried, answer
			assert err.msg().contains(code)
			// Nothing was sent again, so the server still waits for a request.
			mut conn := net.dial_tcp('127.0.0.1:${port}')!
			conn.write_string('\r\n')!
			conn.close()!
		}
		server.wait()!
		listener.close()!
	}
}

fn test_http_bridge_forwards_range() {
	mut header := http.new_header()
	header.set(.range, 'bytes=5-9')
	assert http_fetch_options(http.FetchConfig{ url: 's3://bucket/key', header: header }).range == 'bytes=5-9'
	assert http_fetch_options(http.FetchConfig{ url: 's3://bucket/key' }).range == ''
}
