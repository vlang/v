module target

const minimal_manifest = '{"schema":1,"name":"cortex-m7","os":"none","arch":"arm32"}'

fn host_spec() TargetSpec {
	return TargetSpec{
		schema:        1
		name:          'host'
		os:            'linux'
		family:        'unix'
		arch:          'amd64'
		triple:        'x86_64-unknown-linux-gnu'
		data_model:    DataModel{
			pointer:     8
			long:        8
			int:         4
			char_signed: true
		}
		endian:        'little'
		float_abi:     'hard'
		libc:          'hosted'
		threads:       true
		object_format: 'elf'
		entry:         'main'
		backend:       'c'
	}
}

fn decode_or_panic(text string) TargetSpec {
	return decode(text) or { panic(err) }
}

fn test_decode_reads_every_field() {
	spec := decode_or_panic('{
		"schema": 1,
		"name": "cortex-m7",
		"os": "none",
		"family": "bare",
		"arch": "arm32",
		"triple": "thumbv7em-none-eabi",
		"aliases": ["cortex_m7"],
		"data_model": {"pointer": 4, "long": 4, "int": 4, "char_signed": false},
		"endian": "little",
		"float_abi": "soft",
		"libc": "none",
		"threads": false,
		"object_format": "elf",
		"entry": "_start",
		"linker_script": "boards/cortex_m7/link.ld",
		"platform_dir": "boards/cortex_m7",
		"backend": "c",
		"profile": "freestanding",
		"preludes": ["runtime.v"],
		"defines": ["myboard"],
		"suffixes": [".myboard.v"]
	}')
	assert spec.schema == 1
	assert spec.name == 'cortex-m7'
	assert spec.os == 'none'
	assert spec.family == 'bare'
	assert spec.arch == 'arm32'
	assert spec.triple == 'thumbv7em-none-eabi'
	assert spec.aliases == ['cortex_m7']
	assert spec.data_model.pointer == 4
	assert spec.data_model.long == 4
	assert spec.data_model.int == 4
	assert !spec.data_model.char_signed
	assert spec.endian == 'little'
	assert spec.float_abi == 'soft'
	assert spec.libc == 'none'
	assert !spec.threads
	assert spec.object_format == 'elf'
	assert spec.entry == '_start'
	assert spec.linker_script == 'boards/cortex_m7/link.ld'
	assert spec.platform_dir == 'boards/cortex_m7'
	assert spec.backend == 'c'
	assert spec.profile == 'freestanding'
	assert spec.preludes == ['runtime.v']
	assert spec.defines == ['myboard']
	assert spec.suffixes == ['.myboard.v']
}

fn test_decode_keeps_the_threads_default() {
	spec := decode_or_panic(minimal_manifest)
	assert spec.threads
	assert spec.aliases.len == 0
	assert spec.preludes.len == 0
	assert spec.defines.len == 0
	assert spec.suffixes.len == 0
}

fn test_decode_rejects_malformed_json() {
	for text in ['', '{', '{"schema":', '[]', '{"schema":"one"}', '{"schema":1,}', '{"schema":1} extra',
		'{"name":"unterminated}', '{"schema":1 "name":"x"}', '{"name":"a\tb"}'] {
		if _ := decode(text) {
			assert false, 'decode should reject `${text}`'
		}
	}
}

fn test_decode_ignores_unknown_keys() {
	spec := decode_or_panic('{"schema":1,"name":"board","os":"none","arch":"arm32",' +
		'"future_field":{"nested":[1,2,{"x":true}]},"another":"value"}')
	assert spec.name == 'board'
	assert spec.os == 'none'
	assert spec.arch == 'arm32'
}

fn test_with_defaults_fills_the_schema_v1_table() {
	host := host_spec()
	resolved := decode_or_panic(minimal_manifest).with_defaults(host)
	assert resolved.name == 'cortex-m7'
	assert resolved.os == 'none'
	assert resolved.family == 'none'
	assert resolved.arch == 'arm32'
	assert resolved.triple == 'arm32-none'
	assert resolved.data_model.pointer == host.data_model.pointer
	assert resolved.data_model.long == host.data_model.long
	assert resolved.data_model.int == host.data_model.int
	assert resolved.data_model.char_signed == host.data_model.char_signed
	assert resolved.endian == 'little'
	assert resolved.float_abi == 'hard'
	assert resolved.libc == 'hosted'
	assert resolved.threads
	assert resolved.object_format == 'elf'
	assert resolved.entry == 'main'
	assert resolved.backend == 'c'
	assert resolved.profile == ''
	assert resolved.linker_script == ''
	assert resolved.platform_dir == ''
}

fn test_with_defaults_keeps_explicit_values() {
	host := host_spec()
	spec := decode_or_panic('{
		"schema": 1,
		"name": "board",
		"os": "none",
		"arch": "arm32",
		"data_model": {"pointer": 4, "long": 4, "int": 4, "char_signed": false},
		"endian": "big",
		"float_abi": "softfp",
		"libc": "custom",
		"threads": false,
		"object_format": "raw",
		"entry": "_start",
		"backend": "ext:./mybackend",
		"profile": "freestanding"
	}')
	resolved := spec.with_defaults(host)
	assert !resolved.data_model.char_signed
	assert resolved.data_model.pointer == 4
	assert resolved.endian == 'big'
	assert resolved.float_abi == 'softfp'
	assert resolved.libc == 'custom'
	assert !resolved.threads
	assert resolved.object_format == 'raw'
	assert resolved.entry == '_start'
	assert resolved.backend == 'ext:./mybackend'
	assert resolved.profile == 'freestanding'
}

fn test_with_defaults_inherits_arch_and_fills_partial_data_model() {
	host := host_spec()
	spec := TargetSpec{
		os:         'linux'
		data_model: DataModel{
			pointer: 4
		}
	}
	resolved := spec.with_defaults(host)
	assert resolved.arch == host.arch
	assert resolved.triple == 'amd64-linux'
	assert resolved.data_model.pointer == 4
	assert resolved.data_model.long == host.data_model.long
	assert resolved.data_model.int == host.data_model.int
}

fn test_validate_accepts_a_minimal_manifest() {
	spec := decode_or_panic(minimal_manifest)
	assert spec.validate('boards/cortex_m7') == []
}

fn test_validate_accepts_an_empty_optional_field() {
	spec := TargetSpec{
		schema: 1
		name:   'board'
		os:     'none'
		arch:   'arm32'
	}
	assert spec.validate('') == []
}

fn test_validate_reports_every_problem() {
	invalid := TargetSpec{
		schema:        2
		name:          ''
		os:            ''
		arch:          ''
		endian:        'middle'
		float_abi:     'mixed'
		libc:          'sometimes'
		object_format: 'pe'
		data_model:    DataModel{
			pointer:     -1
			char_signed: true
		}
		linker_script: '/etc/passwd'
		platform_dir:  '../outside'
		preludes:      ['../escape.v', 'ok.v']
	}
	problems := invalid.validate('boards/cortex_m7')
	assert problems.len == 14, problems.str()
	for expected in ['schema must be 1', 'name must not be empty', 'os must not be empty',
		'arch must not be empty', 'endian must be', 'float_abi must be', 'libc must be',
		'object_format must be', 'data_model.pointer', 'data_model.long', 'data_model.int',
		'`linker_script` must be relative', '`platform_dir` path `../outside` escapes',
		'`preludes` path `../escape.v` escapes'] {
		assert problems.any(it.contains(expected)), 'missing `${expected}` in ${problems}'
	}
}

fn test_validate_checks_paths_against_the_manifest_directory() {
	cases := [
		PathCase{'', false},
		PathCase{'boards/cortex_m7/link.ld', false},
		PathCase{'./boards/link.ld', false},
		PathCase{'boards/../link.ld', false},
		PathCase{'boards/cortex_m7', false},
		PathCase{'../link.ld', true},
		PathCase{'boards/../../link.ld', true},
		PathCase{'/etc/link.ld', true},
	]
	for c in cases {
		spec := TargetSpec{
			schema:        1
			name:          'board'
			os:            'none'
			arch:          'arm32'
			linker_script: c.value
		}
		problems := spec.validate('boards/cortex_m7')
		if c.want_problem {
			assert problems.len == 1, '${c.value}: ${problems}'
			assert problems[0].contains('linker_script')
		} else {
			assert problems.len == 0, '${c.value}: ${problems}'
		}
	}
}

fn test_to_json_round_trips() {
	host := host_spec()
	spec := decode_or_panic(minimal_manifest).with_defaults(host)
	text := spec.to_json()
	assert text.contains('"threads": true')
	decoded := decode_or_panic(text)
	assert decoded.name == spec.name
	assert decoded.os == spec.os
	assert decoded.family == spec.family
	assert decoded.arch == spec.arch
	assert decoded.data_model.pointer == spec.data_model.pointer
	assert decoded.threads == spec.threads
	assert decoded.entry == spec.entry
}

struct PathCase {
	value        string
	want_problem bool
}
