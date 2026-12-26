import x.clicontract

fn test_external_diagnostic_fields_and_redaction() {
	env := clicontract.ErrorEnvelope{
		code:      'io'
		message:   'api_key=sample%20value failed'
		severity:  'error'
		subsystem: 'test'
		file:      'main.v'
		line:      8
		column:    5
		details:   [r'token="sample\" value" ignored', 'secret="unfinished text']
	}
	assert env.contract_version == clicontract.version
	out := env.to_json()
	assert out.contains('"file":"main.v","line":8,"column":5')
	assert out.contains('"message":"api_key=[REDACTED] failed"')
	assert out.contains('"details":["token=[REDACTED] ignored","secret=[REDACTED]"]')
}
