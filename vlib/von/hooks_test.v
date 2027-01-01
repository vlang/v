module von

import os

enum VonMode {
	unknown
	fast
	safe
}

pub fn (mut m VonMode) from_von(value Value) ! {
	if value is string {
		match value {
			'.fast' { m = .fast }
			'.safe' { m = .safe }
			else { return error('unknown mode "${value}"') }
		}
	} else {
		return error('expected enum literal')
	}
}

pub fn (m VonMode) to_von() Value {
	return Value(match m {
		.fast { '.fast' }
		.safe { '.safe' }
		else { '.unknown' }
	})
}

struct VonSecret {
pub mut:
	raw string
}

pub fn (mut s VonSecret) from_von(value Value) ! {
	if value is string {
		s.raw = value.to_upper()
	} else {
		return error('expected string')
	}
}

pub fn (s VonSecret) to_von() Value {
	return Value('vault:${s.raw}')
}

struct VonHookCfg {
	mode   VonMode
	secret VonSecret
	tags   []?string
	limits map[string]?int
	opt    ?string
}

fn test_from_von_and_to_von_hooks() {
	source := "VonHookCfg {
		mode: .fast
		secret: 'token'
		tags: ['a', null, 'b']
		limits: { cpu: 4, mem: null }
		opt: null
	}"
	cfg := decode[VonHookCfg](source)!
	assert cfg.mode == .fast
	assert cfg.secret.raw == 'TOKEN'
	assert cfg.tags.len == 3
	assert cfg.tags[0] or { '' } == 'a'
	assert cfg.tags[1] == none
	assert cfg.tags[2] or { '' } == 'b'
	assert cfg.limits['cpu'] or { 0 } == 4
	assert cfg.limits['mem'] == none
	assert cfg.opt == none

	check_hook_encoding(cfg)
}

fn check_hook_encoding(cfg VonHookCfg) {
	text := encode(cfg)
	assert text.contains('mode: .fast')
	assert text.contains("secret: 'vault:TOKEN'")
	assert text.contains('null')
}

fn test_from_von_to_von_round_trip() {
	encoded := "VonHookCfg {
		mode: .fast
		secret: 'vault:TOKEN'
		tags: ['a', null]
		limits: { cpu: 4 }
		opt: null
	}"
	reloaded := decode[VonHookCfg](encoded)!
	assert reloaded.mode == .fast
	assert reloaded.secret.raw == 'VAULT:TOKEN'
}

fn test_from_von_hook_error_propagates() {
	decode[VonHookCfg]('VonHookCfg { mode: .bogus }') or {
		assert err.msg().contains('unknown mode')
		return
	}
	assert false
}

fn test_optional_payload_in_struct_field() {
	cfg := decode[VonHookCfg]("VonHookCfg { mode: .fast opt: 'present' }")!
	assert cfg.opt or { '' } == 'present'
	encoded := encode(cfg)
	assert encoded.contains("opt: 'present'")
	assert (decode[VonHookCfg](encoded)!.opt or { '' }) == 'present'
}

fn test_to_von_and_from_von_files() {
	dir := os.join_path(os.vtmp_dir(), '${@FN}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'hooks.von')
	cfg := VonHookCfg{
		mode:   .safe
		secret: VonSecret{ raw: 'k' }
	}
	to_file(path.clone(), cfg)!
	loaded := from_file[VonHookCfg](path)!
	assert loaded.mode == .safe
	assert loaded.secret.raw == 'VAULT:K'
}
