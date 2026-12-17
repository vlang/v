module vnativebench

fn test_markdown_report_contains_workload_tables() {
	report := Report{
		host:      'test-host'
		platform:  'linux'
		backends:  ['c', 'amd64']
		baseline:  'c'
		runs:      3
		warmup:    1
		size:      'small'
		metrics:   ['time', 'size']
		workloads: ['demo']
		results:   [
			BackendRun{
				workload:        'demo'
				backend:         'c'
				checksum:        '42'
				samples:         [0.2, 0.21]
				median:          0.205
				ci_low:          0.2
				ci_high:         0.21
				speedup:         1.0
				speedup_ci_low:  1.0
				speedup_ci_high: 1.0
			},
			BackendRun{
				workload:    'demo'
				backend:     'amd64'
				skipped:     true
				skip_reason: 'not available on this host'
			},
		]
	}
	md := report.to_markdown()
	assert md.contains('## demo')
	assert md.contains('| c |')
	assert md.contains('skipped')
	assert md.contains('not available on this host')
}

fn test_json_report_round_trips() {
	report := Report{
		host:      'test-host'
		backends:  ['c']
		baseline:  'c'
		workloads: ['demo']
	}
	text := report.json_text()
	assert text.contains('"host":"test-host"')
	assert text.contains('"backends":["c"]')
}
