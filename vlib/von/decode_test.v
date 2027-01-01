module von

import os

enum VonColor {
	red  = 1
	blue = 2
}

struct VonPoint {
	x int
	y int
}

struct VonInner {
	label string
	count u16 = 7
}

struct VonAllTypes {
	name    string
	flag    bool
	small   i8
	big     i64
	whole   u64
	ratio   f32
	precise f64
	color   VonColor
	opt     ?string
	inner   VonInner
	points  []VonPoint
	tags    map[string][]string
	skipped string @[skip]
	renamed string @[von.Von('custom_key')]
}

fn test_decode_all_types() {
	source := "VonAllTypes {
		name: 'app'
		flag: true
		small: -12
		big: 9000000000
		whole: 5000000000
		ratio: 1.5
		precise: 0.125
		color: 2
		inner: {
			label: 'nested'
		}
		points: [{ x: 1, y: 2 }, { x: 3, y: 4 }]
		tags: { a: ['x', 'y'], b: [] }
		custom_key: 'renamed'
		skipped: 'ignored'
		unknown: 'allowed'
	}"
	cfg := decode[VonAllTypes](source.clone())!
	assert cfg.name == 'app'
	assert cfg.flag
	assert cfg.small == -12
	assert cfg.big == 9000000000
	assert cfg.whole == 5000000000
	assert cfg.ratio == 1.5
	assert cfg.precise == 0.125
	assert cfg.color == .blue
	assert cfg.opt == none
	assert cfg.inner.label == 'nested'
	assert cfg.inner.count == 7
	assert cfg.points.len == 2
	assert cfg.points[1].x == 3
	assert cfg.points[1].y == 4
	assert cfg.tags['a'] == ['x', 'y']
	assert cfg.tags['b'].len == 0
	assert cfg.renamed == 'renamed'
	assert cfg.skipped == ''
}

fn test_decode_strict_rejects_unknown_keys() {
	source := "VonInner {
		label: 'ok'
		extra: 1
	}"
	decode[VonInner](source.clone(), strict: true) or {
		e := err as Error
		assert e.detail.contains('extra')
		return
	}
	assert false
}

struct VonRequiredStruct {
	value string @[required]
	count int = 3
}

fn test_decode_required_and_defaults() {
	cfg := decode[VonRequiredStruct]("VonRequiredStruct { value: 'here' }")!
	assert cfg.value == 'here'
	assert cfg.count == 3

	decode[VonRequiredStruct]('VonRequiredStruct {}') or {
		e := err as Error
		assert e.detail.contains('value')
		return
	}
	assert false
}

fn test_decode_root_mismatch() {
	decode[VonInner]("Settings { label: 'x' }") or {
		e := err as Error
		assert e.detail.contains('expected root "VonInner"')
		return
	}
	assert false

	cfg := decode[VonInner]("Settings { label: 'x' }", root: 'Settings')!
	assert cfg.label == 'x'
}

fn test_decode_type_and_range_errors() {
	cases := [
		'VonInner { label: 42 }',
		'VonInner { label: true }',
		"VonInner { label: ['a'] }",
		"VonInner { label: { a: 'b' } }",
		'VonInner { count: -1 }',
		'VonInner { count: 70000 }',
		'VonInner { count: 1.5 }',
		"VonAllTypes { points: 'nope' }",
		"VonAllTypes { tags: ['a'] }",
	]
	for source in cases {
		mut failed := false
		decode[VonAllTypes](source.clone()) or {
			assert err is Error
			assert err.line >= 1
			assert err.column >= 1
			failed = true
		}
		if source.starts_with('VonInner') {
			decode[VonInner](source.clone()) or {
				assert err is Error
				failed = true
			}
		}
		assert failed, 'expected error for: ${source}'
	}
}

fn test_decode_option_error_position() {
	decode[VonAllTypes]("VonAllTypes {
		name: 'ok'
		opt: 123
	}") or {
		e := err as Error
		assert e.detail.contains('opt')
		assert e.line == 3
		assert e.column == 8
		return
	}
	assert false
}

fn test_decode_strict_allows_skipped_keys() {
	source := "VonAllTypes {
		name: 'app'
		skipped: 'present'
	}"
	cfg := decode[VonAllTypes](source.clone(), strict: true)!
	assert cfg.name == 'app'
	assert cfg.skipped == ''
}

fn test_decode_strict_propagates_to_nested_structs() {
	source := "VonAllTypes {
		inner: {
			label: 'ok'
			extra: 1
		}
	}"
	decode[VonAllTypes](source.clone(), strict: true) or {
		e := err as Error
		assert e.detail.contains('inner.extra')
		return
	}
	assert false
	cfg := decode[VonAllTypes](source.clone())!
	assert cfg.inner.label == 'ok'
	assert cfg.inner.count == 7
}

fn test_decode_u64_full_range() {
	cfg := decode[VonAllTypes]('VonAllTypes { whole: 18446744073709551615 }')!
	assert cfg.whole == u64(18446744073709551615)
	decode[VonAllTypes]('VonAllTypes { whole: 18446744073709551616 }') or {
		e := err as Error
		assert e.detail.contains('invalid integer')
		return
	}
	assert false
	decode[VonInner]('VonInner { count: 18446744073709551615 }') or {
		e := err as Error
		assert e.detail.contains('out of range')
		return
	}
	assert false
}

fn test_from_file_reads_and_reports_path() {
	dir := os.join_path(os.vtmp_dir(), '${@FN}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'inner.von')
	os.write_file(path.clone(), "VonInner { label: 'from disk' count: 9 }")!
	cfg := from_file[VonInner](path.clone())!
	assert cfg.label == 'from disk'
	assert cfg.count == 9

	missing := os.join_path(dir, 'missing.von')
	from_file[VonInner](missing) or {
		e := err as Error
		assert e.path == missing
		assert e.detail.contains('cannot read file')
		return
	}
	assert false
}
