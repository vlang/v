// Copyright (c) 2026 The V Authors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module clicontract

import json2

fn test_version_and_exit_codes() {
	assert version == 'v1'
	assert exit_usage == 2
	assert exit_parse == 3
	assert exit_runtime == 4
	assert exit_io == 5
	assert exit_internal == 6
}

fn test_redact_secrets_replaces_known_token_shapes() {
	assert redact_secrets('Authorization: Bearer eyJhbGciOiJIUzI1NiJ9.aa') == 'Authorization: Bearer [REDACTED]'
	assert redact_secrets('token sk-proj-abc123XYZ_456') == 'token [REDACTED]'
	assert redact_secrets('key ghp_1234567890abcdef') == 'key [REDACTED]'
	assert redact_secrets('api_key=supersecretvalue') == 'api_key=[REDACTED]'
	assert redact_secrets('api_key="quoted value"') == 'api_key=[REDACTED]'
	assert redact_secrets('plain diagnostic without secrets') == 'plain diagnostic without secrets'
	// Redaction is idempotent and redacts details too.
	once := redact_secrets('Bearer abcdefgh api_key=sk-proj-12345678')
	assert !once.contains('abcdefgh') && !once.contains('12345678')
	assert redact_secrets(once) == once
}

fn test_error_envelope_redacts_and_serializes_deterministically() {
	env := error_envelope('usage', 'bad flag api_key=secret123', 'error', 'v cover')
	assert env.contract_version == version
	assert env.message == 'bad flag api_key=[REDACTED]'
	assert !env.to_json().contains('secret123')
	first := env.to_json()
	for _ in 0 .. 3 {
		assert env.to_json() == first
	}
	assert first.starts_with('{"contract_version":"v1","code":"usage","message":')
	assert first.contains('"severity":"error","subsystem":"v cover"')
	assert !first.contains('"file"') && !first.contains('"details"')
	decoded := json2.decode[ErrorEnvelope](first)!
	assert decoded.contract_version == 'v1'
	assert decoded.code == 'usage'
	assert decoded.severity == 'error'
	assert decoded.subsystem == 'v cover'
	assert decoded.file == none
}

fn test_error_envelope_optional_members_and_details_redaction() {
	env := ErrorEnvelope{
		contract_version: version
		code:             'io'
		message:          'cannot read file'
		severity:         'error'
		subsystem:        'v cover'
		file:             'C:/src/main.v'
		line:             12
		column:           4
		details:          ['Bearer abcdefgh', 'ghp_1234567890abcdef']
	}
	out := env.to_json()
	assert out.contains('"file":"C:/src/main.v"')
	assert out.contains('"line":12,"column":4')
	assert out.contains('"details":["Bearer [REDACTED]","[REDACTED]"]')
	assert !out.contains('abcdefgh') && !out.contains('ghp_1234567890abcdef')
	decoded := json2.decode[ErrorEnvelope](out)!
	assert decoded.line or { panic('missing line') } == 12
	assert decoded.column or { panic('missing column') } == 4
	assert decoded.details or { panic('missing details') } == [
		'Bearer [REDACTED]',
		'[REDACTED]',
	]
}

fn test_redact_common_credentials() {
	for input, expected in {
		'token: Bearer sample':                      'token: [REDACTED]'
		'password=sample':                           'password=[REDACTED]'
		'Password: sample failed':                   'Password: [REDACTED] failed'
		r'{"api_key":"abc\" def", "token" : "xyz"}': '{"api_key":"[REDACTED]", "token" : "[REDACTED]"}'
		'Authorization: Basic Zm9vOmJhcg==':         'Authorization: Basic [REDACTED]'
		'https://user:sample@example.com/path':      'https://[REDACTED]@example.com/path'
		'https://example.com/path@here':             'https://example.com/path@here'
		'Basic diagnostics':                         'Basic diagnostics'
	} {
		assert redact_secrets(input) == expected
		assert redact_secrets(expected) == expected
	}
}

fn test_empty_assignment_preserves_next_line() {
	assert redact_secrets('token=\nstatus: failed') == 'token=[REDACTED]\nstatus: failed'
	assert redact_secrets('secret= \t\r\nnext') == 'secret= \t[REDACTED]\r\nnext'
	assert redact_secrets('{"password":\n "sample"}') == '{"password":\n "[REDACTED]"}'
}

fn test_redact_nested_credentials() {
	for input, expected in {
		'token="password"="sample value" ok':       'token="password"=[REDACTED] ok'
		'token="password=sample value" ok':         'token=[REDACTED] ok'
		'token=password="abc"suffix ok':            'token=password=[REDACTED] ok'
		'token=secret:\nnext diagnostic':           'token=[REDACTED]\nnext diagnostic'
		'token: "password": "sample value"':        'token: "password": "[REDACTED]"'
		'invalid token: api_key="sample value"':    'invalid token: api_key=[REDACTED]'
		'secret: Password = "sample value" failed': 'secret: Password = [REDACTED] failed'
		'"token": Bearer sample':                   '"token": [REDACTED]'
		'"token": \'sample value\'':                '"token": \'[REDACTED]\''
		'password=sample,more':                     'password=[REDACTED]'
	} {
		assert redact_secrets(input) == expected
		assert redact_secrets(expected) == expected
	}
}

fn test_nested_assignment_boundaries() {
	for input, expected in {
		'token=abc,def==':                                'token=[REDACTED]'
		'token=abc,def=':                                 'token=[REDACTED]'
		'token=abc,def==,ok=true':                        'token=[REDACTED],ok=true'
		'token=password="abc","secret" : "sample value"': 'token=password=[REDACTED],"secret" : "[REDACTED]"'
		'token=password="abc",secret="sample value" ok':  'token=password=[REDACTED],secret=[REDACTED] ok'
		'token=password:"abc"suffix ok':                  'token=password:[REDACTED] ok'
		'token=password="abc"suffix,ok=true':             'token=password=[REDACTED],ok=true'
	} {
		assert redact_secrets(input) == expected
		assert redact_secrets(expected) == expected
	}
}

fn test_padding_before_diagnostic_text() {
	for input, expected in {
		'token=abc,def= failed':               'token=[REDACTED] failed'
		'token=abc,c2VjcmV0MTI= failed':       'token=[REDACTED] failed'
		'token=abc,def=\tfailed':              'token=[REDACTED]\tfailed'
		'token=abc,secret= "sample value" ok': 'token=[REDACTED],secret= [REDACTED] ok'
	} {
		assert redact_secrets(input) == expected
		assert redact_secrets(expected) == expected
		once := redact_secrets('{"msg":' + json2.encode(input) + ',"ok":true}')
		assert once == '{"msg":' + json2.encode(expected) + ',"ok":true}'
		assert redact_secrets(once) == once
		_ := json2.decode[json2.Any](once)!
	}
}

fn test_redact_compact_json_credentials() {
	for input, expected in {
		'{"msg":"token=abc","password":"sample value"}':         '{"msg":"token=[REDACTED]","password":"[REDACTED]"}'
		'["token=abc",{"password":"sample value"}]':             '["token=[REDACTED]",{"password":"[REDACTED]"}]'
		r'{"msg":"token=\"sample value\"","ok":true}':           '{"msg":"token=[REDACTED]","ok":true}'
		'{"msg":"token=abc","ok":true}':                         '{"msg":"token=[REDACTED]","ok":true}'
		'{"token":0,"ok":true}':                                 '{"token":"[REDACTED]","ok":true}'
		'{"token":null,"password":"sample value"}':              '{"token":"[REDACTED]","password":"[REDACTED]"}'
		'{"secret":false,"api_key":"sample value","token":123}': '{"secret":"[REDACTED]","api_key":"[REDACTED]","token":"[REDACTED]"}'
		'{"token":[1, {"key":"}"}],"password":"sample value"}':  '{"token":"[REDACTED]","password":"[REDACTED]"}'
	} {
		once := redact_secrets(input)
		assert once == expected
		assert redact_secrets(once) == once
		_ := json2.decode[json2.Any](once)!
	}
}
