// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module s3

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
