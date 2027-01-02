module parser

import v.pref

fn test_comptime_if_valid_bang_conditions() {
	source := "module main

struct Foo {}

@[if !windows]
fn guarded_a() {}

@[if !no_bounds_checking ?; inline]
fn guarded_b() {}

@[if !static ?]
fn guarded_c() {}

@[if !asm ?]
fn guarded_d() {}

fn check_types[T](x T) {
	\$if T is !int {}
	\$if T !is !int {}
	\$if T is ! {}
	\$if T is ! && linux {}
	\$if T is fn () ! {}
	\$if T is fn () ! && linux {}
	\$if T is fn () !int {}
	\$if T is fn (a fn (int) string) ! {}
	\$if T is fn (a thread !) {}
	\$if T is fn (mut thread !) {}
	\$if T is fn (mut a thread !) {}
	\$if T is fn (a int, b thread !) ! {}
	\$if T is fn (a int, b thread !) ! && linux {}
	\$if T is &&thread ! {}
	\$if T is &&thread !int {}
	\$if T is &&thread ! && linux {}
	\$if T is chan thread ! {}
	\$if T is shared thread ! {}
	\$if T in [int, !string, fn () !, thread !, &&thread !, fn (a thread !) !] {}
	\$if T !in [int, string] {}
	\$if T is thread ! {}
	\$if T is thread !int {}
	\$if T is []thread ! {}
	\$if T is fn () thread ! {}
	\$if T is []!int {}
	\$if T is map[string]!int {}
	\$if T is !&&int {}
	\$if T is !&&int && linux {}
	\$if (T is &&thread !) && !windows {}
	\$if &&thread ! is &&thread ! {}
	\$if sizeof(thread !) > 0 {}
	\$if sizeof[thread !]() > 0 {}
	\$if typeof[fn () !]().idx == 0 {}
	\$if !isreftype(T) {}
	\$if isreftype(fn () !) {}
	\$if isreftype(thread !) {}
	\$if !isreftype(thread !) {}
	\$if isreftype[fn () !]() {}
	\$if isreftype[thread !]() {}
}

fn main() {
	\$if linux {}
	\$if !linux {}
	\$if linux ? {}
	\$if !linux ? {}
	\$if !static ? {}
	\$if !asm ? {}
	\$if !shared ? {}
	\$if !go ? {}
	\$if !isreftype(int) {}
	\$if !!linux {}
	\$if !(linux || macos) {}
	\$if (!linux) && !windows {}
	\$if @OS != 'windows' {}
	\$if @OS == 'linux!' {}
	\$if !Foo is !Foo {}
	\$if linux && !Foo is !Foo {}
	\$if ! is ! {}
	\$if ! in [!, int] {}
	\$if !\$pkgconfig('nonexistent') {}
	\$if !\$d('flag', false) {}
	\$if linux &&
		!windows {}
	\$if !
		windows {}
}
"
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_if_valid_bang.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_comptime_if_trailing_and_dangling_bang_rejected() {
	conditions := [
		'linux!',
		'linux! && x64',
		'linux && x64!',
		'!linux!',
		'(linux)!',
		'(linux!)',
		'!(linux!)',
		'linux ? !',
		'linux! ?',
		'true!',
		'thread!',
		'!',
		'! && linux',
		'linux && !',
		'(!)',
		'! ?',
		'!&&x64',
		'linux && !&&x64',
		'T is int && !&&x64',
		'T is fn () ! && !&&x64',
		'!&&x64 && T is int',
		'!&x64',
		'!+x64',
		'!-x64',
		'!~x64',
		'!.x64',
		'!..x64',
		'foo[0]!',
		'foo[0]!&&x64',
		'foo[0]! + 1',
		'foo[0]! - 1',
		'foo[0]! & 1',
		'foo[0]!&&T is int',
		'T is int!',
		'T is fn () !!',
		'T is !!int',
		'T is thread !!',
		'T is []!',
		'T is !+x64',
		'T in [int, string]!',
		'T in [int!]',
		'!static!',
		'!isreftype(T)!',
		'isreftype(int!)',
		'sizeof[int!]() > 0',
		'! as linux',
		'! or linux',
	]
	mut source := 'module main\nfn check[T](foo []int) {\n'
	for cond in conditions {
		source += '\t\$if ${cond} {}\n'
	}
	source += '}\n'
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_if_invalid_bang.v', source)
	assert p.diagnostics.len == conditions.len, p.diagnostics.str()
	for i, cond in conditions {
		diagnostic := p.diagnostics[i]
		assert diagnostic.line == 3 + i, '`${cond}`: ${diagnostic}'
		assert diagnostic.message == 'unexpected token `!`', '`${cond}`: ${diagnostic}'
	}
}

fn test_comptime_if_trailing_bang_in_all_contexts() {
	source := 'module main

\$if linux! {
	const top_x = 1
}

@[if linux!]
fn attr_fn_a() {}

@[if !; inline]
fn attr_fn_b() {}

@[if !&&x64]
fn attr_fn_c() {}

enum Kind {
	\$if linux! {
		a
	} \$else {
		b
	}
}

fn main() {
	\$if true {
	} \$else \$if macos! {
	}
	_ := \$if linux! { 1 } \$else { 2 }
}
'
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_if_invalid_bang_contexts.v', source)
	expected_lines := [3, 7, 10, 13, 17, 26, 28]
	assert p.diagnostics.len == expected_lines.len, p.diagnostics.str()
	for i, line in expected_lines {
		diagnostic := p.diagnostics[i]
		assert diagnostic.line == line, '${diagnostic}'
		assert diagnostic.message == 'unexpected token `!`', '${diagnostic}'
	}
}
