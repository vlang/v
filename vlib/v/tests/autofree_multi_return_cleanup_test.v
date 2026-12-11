import os

const autofree_multi_return_source = r"struct Payload {
 name string
}
fn result_values(n int) !(string, Payload, string) {
 return 'a'.repeat(n), Payload{'b'.repeat(n)}, 'c'.repeat(n)
}
fn option_values(ok bool, n int) ?(string, Payload, string) {
 if !ok { return none }
 return 'd'.repeat(n), Payload{'e'.repeat(n)}, 'f'.repeat(n)
}
fn plain_values(n int) (string, Payload, string) {
 return 'g'.repeat(n), Payload{'h'.repeat(n)}, 'i'.repeat(n)
}
fn result_ignored(n int) int {
 _, _, b := result_values(n) or { return 0 }
 assert b[0] == `c`
 return b.len
}
fn result_retained(n int) int {
 a, s, b := result_values(n) or { return 0 }
 assert a[0] == `a` && s.name[0] == `b` && b[0] == `c`
 return a.len + s.name.len + b.len
}
fn result_propagated(n int) !int {
 a, s, b := result_values(n)!
 assert a[0] == `a` && s.name[0] == `b` && b[0] == `c`
 return a.len + s.name.len + b.len
}
fn option_ignored(n int) int {
 _, s, _ := option_values(true, n) or { return 0 }
 return s.name.len
}
fn option_fallback(n int) int {
 a, s, b := option_values(false, n) or {
  'j'.repeat(n), Payload{'k'.repeat(n)}, 'l'.repeat(n)
 }
 return a.len + s.name.len + b.len
}
fn all_ignored(n int) {
 _, _, _ := plain_values(n)
}
fn aliases(p Payload, s string) (Payload, string) {
 return p, s
}
fn borrowed(n int) {
 p := Payload{'m'.repeat(n)}
 s := 'n'.repeat(n)
 if n > 0 {
  a, b := aliases(p, s)
  assert a.name.len == n
  assert b.len == n
 }
 assert p.name.len == n
 assert s.len == n
}
fn borrowed_ignored(n int) {
 p := Payload{'o'.repeat(n)}
 s := 'p'.repeat(n)
 _, _ := aliases(p, s)
 assert p.name.len == n
 assert s.len == n
}
fn option_aliases(p Payload, s string, ok bool) ?(Payload, string) {
 if !ok { return none }
 return p, s
}
fn borrowed_option(n int, ok bool) {
 p := Payload{'q'.repeat(n)}
 s := 'r'.repeat(n)
 a, b := option_aliases(p, s, ok) or {
  Payload{'s'.repeat(n)}, 't'.repeat(n)
 }
 assert a.name.len == n
 assert b.len == n
 assert p.name.len == n
 assert s.len == n
}
fn borrowed_fallback(n int) {
 a := 'u'.repeat(n)
 p := Payload{'v'.repeat(n)}
 b := 'w'.repeat(n)
 x, y, z := option_values(false, n) or { a, p, b }
 assert x.len + y.name.len + z.len == n * 3
 assert a.len + p.name.len + b.len == n * 3
}
fn escaped(n int) string {
 a, _, _ := result_values(n) or { return '' }
 return a
}
fn escaped_result(n int) {
 a := escaped(n)
 assert a.len == n
}
fn literal_values() (string, string) {
 return 'literal', 'value'
}
fn literals() {
 _, b := literal_values()
 assert b == 'value'
 _, _ := literal_values()
}
fn field_values(p Payload) (string, string) {
 return p.name.clone(), p.name.clone()
}
fn borrowed_fields(n int) {
 p := Payload{'x'.repeat(n)}
 if n > 0 {
  _, b := field_values(p)
  assert b.len == n
 }
 assert p.name.len == n
}
fn temporary_aliases(n int) {
 a, b := aliases(Payload{'y'.repeat(n)}, 'z'.repeat(n))
 assert a.name.len == n
 assert b.len == n
}
fn identity_payload(p Payload) Payload { return p }
fn identity_string(s string) string { return s }
fn fallback_calls(n int) {
 p := Payload{'x'.repeat(n)}
 s := 'y'.repeat(n)
 a, b := option_aliases(p, s, false) or { identity_payload(p), identity_string(s) }
 assert a.name.len + b.len == n * 2
 assert p.name.len + s.len == n * 2
}
fn repeated_string(s string) (string, string) { return s, s }
fn repeated_option(s string) ?(string, string) { return s, s }
fn repeated_temporary(n int) {
 a, b := repeated_string('z'.repeat(n))
 assert a == 'zzz' && b == 'zzz'
}
fn repeated_discarded(n int) {
 _, b := repeated_string('z'.repeat(n))
 assert b == 'zzz'
}
fn repeated_optional(n int) {
 _, b := repeated_option('z'.repeat(n)) or { return }
 assert b == 'zzz'
}
fn nested_aliases(n int) {
 p := Payload{'x'.repeat(n)}
 s := 'y'.repeat(n)
 if n > 0 {
  a, b := aliases(identity_payload(p), identity_string(s))
  assert a.name.len + b.len == n * 2
 }
 assert p.name.len + s.len == n * 2
}
fn optional_literals(ok bool) ?(string, string) {
 if !ok { return none }
 return 'a', 'b'
}
fn branch_fallback(n int, allocated bool) {
 a, b := optional_literals(false) or {
  if allocated { 'a'.repeat(n), 'b'.repeat(n) } else { 'a', 'b' }
 }
 assert a.len == if allocated { n } else { 1 }
 assert b.len == if allocated { n } else { 1 }
}
fn alias_choice(a string, b string, first bool) (string, string) {
 if first { return a, b }
 return b, a
}
fn named_choices(n int, first bool) {
 a := 'a'.repeat(n)
 b := 'b'.repeat(n)
 if n > 0 {
  x, y := alias_choice(a, b, first)
  assert x == if first { a } else { b }
  assert y == if first { b } else { a }
 }
 assert a.len + b.len == n * 2
}
fn plain_view(n int) (Payload, string) {
 p := Payload{'v'.repeat(n)}
 return p, p.name
}
fn option_view(ok bool, n int) ?(Payload, string) {
 if !ok { return none }
 p := Payload{'v'.repeat(n)}
 return p, p.name
}
fn result_view(n int) !(Payload, string) {
 p := Payload{'v'.repeat(n)}
 return p, p.name
}
fn retained_plain_view(n int) {
 _, name := plain_view(n)
 assert name == 'vvv'
}
fn retained_option_view(n int) {
 _, name := option_view(true, n) or { return }
 assert name == 'vvv'
}
fn retained_propagated_view(n int) ! {
 _, name := result_view(n)!
 assert name == 'vvv'
}
fn retained_fallback_view(n int) {
 _, name := option_view(false, n) or { Payload{'f'.repeat(n)}, 'g'.repeat(n) }
 assert name == 'ggg'
}
fn all_retained_fallback_view(ok bool, n int) {
 owner, name := option_view(ok, n) or { Payload{'f'.repeat(n)}, 'g'.repeat(n) }
 assert owner.name == if ok { 'vvv' } else { 'fff' }
 assert name == if ok { 'vvv' } else { 'ggg' }
}
fn discarded_fallback_view(ok bool, n int) {
 owner, _ := option_view(ok, n) or { Payload{'f'.repeat(n)}, 'g'.repeat(n) }
 assert owner.name == if ok { 'vvv' } else { 'fff' }
}
fn independent_choice(source string, first bool) (string, int) {
 if first { return source.clone(), 1 }
 return source.clone(), 0
}
fn independent_choices(n int) {
 source := 's'.repeat(n)
 if n > 0 {
  value, marker := independent_choice(source, true)
  assert value == 'sss' && marker == 1
 }
 if n > 0 {
  value, marker := independent_choice(source, false)
  assert value == 'sss' && marker == 0
 }
 assert source == 'sss'
}
fn main() {
 eprintln('BEGIN independent_choices')
 independent_choices(3)
 eprintln('END independent_choices')
 eprintln('BEGIN all_retained_view_ok')
 all_retained_fallback_view(true, 3)
 eprintln('END all_retained_view_ok')
 eprintln('BEGIN all_retained_view_none')
 all_retained_fallback_view(false, 3)
 eprintln('END all_retained_view_none')
 eprintln('BEGIN discarded_view_ok')
 discarded_fallback_view(true, 3)
 eprintln('END discarded_view_ok')
 eprintln('BEGIN discarded_view_none')
 discarded_fallback_view(false, 3)
 eprintln('END discarded_view_none')
 eprintln('BEGIN view_plain')
 retained_plain_view(3)
 eprintln('END view_plain')
 eprintln('BEGIN view_option')
 retained_option_view(3)
 eprintln('END view_option')
 eprintln('BEGIN view_propagated')
 retained_propagated_view(3)!
 eprintln('END view_propagated')
 eprintln('BEGIN view_fallback')
 retained_fallback_view(3)
 eprintln('END view_fallback')
 eprintln('BEGIN named_choices')
 named_choices(3, true)
 named_choices(3, false)
 eprintln('END named_choices')
 eprintln('BEGIN repeated_temporary')
 repeated_temporary(3)
 eprintln('END repeated_temporary')
 eprintln('BEGIN repeated_discarded')
 repeated_discarded(3)
 eprintln('END repeated_discarded')
 eprintln('BEGIN repeated_optional')
 repeated_optional(3)
 eprintln('END repeated_optional')
 eprintln('BEGIN nested_aliases')
 nested_aliases(3)
 eprintln('END nested_aliases')
 eprintln('BEGIN branch_fallback_owned')
 branch_fallback(3, true)
 eprintln('END branch_fallback_owned')
 eprintln('BEGIN branch_fallback_literal')
 branch_fallback(3, false)
 eprintln('END branch_fallback_literal')
 eprintln('BEGIN temporary_aliases')
 temporary_aliases(3)
 eprintln('END temporary_aliases')
 eprintln('BEGIN fallback_calls')
 fallback_calls(3)
 eprintln('END fallback_calls')
 eprintln('BEGIN literals')
 literals()
 eprintln('END literals')
 eprintln('BEGIN borrowed_fields')
 borrowed_fields(3)
 eprintln('END borrowed_fields')
 eprintln('BEGIN result_ignored')
 assert result_ignored(3) == 3
 eprintln('END result_ignored')
 eprintln('BEGIN result_retained')
 assert result_retained(4) == 12
 eprintln('END result_retained')
 eprintln('BEGIN propagated')
 assert result_propagated(3)! == 9
 eprintln('END propagated')
 eprintln('BEGIN option_ignored')
 assert option_ignored(3) == 3
 eprintln('END option_ignored')
 eprintln('BEGIN fallback')
 assert option_fallback(3) == 9
 eprintln('END fallback')
 eprintln('BEGIN all_ignored')
 all_ignored(3)
 eprintln('END all_ignored')
 eprintln('BEGIN borrowed')
 borrowed(3)
 eprintln('END borrowed')
 eprintln('BEGIN borrowed_ignored')
 borrowed_ignored(3)
 eprintln('END borrowed_ignored')
 eprintln('BEGIN borrowed_option_ok')
 borrowed_option(3, true)
 eprintln('END borrowed_option_ok')
 eprintln('BEGIN borrowed_option_none')
 borrowed_option(3, false)
 eprintln('END borrowed_option_none')
 eprintln('BEGIN borrowed_fallback')
 borrowed_fallback(3)
 eprintln('END borrowed_fallback')
 eprintln('BEGIN escaped')
 escaped_result(3)
 eprintln('END escaped')
}
"

fn test_autofree_multi_return_slot_cleanup() {
	root := os.join_path(os.vtmp_dir(), 'autofree_multi_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_multi_return_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert !out.output.to_lower().contains('double free'), out.output
		assert !out.output.to_lower().contains('double-free'), out.output
		for region, expected in {
			'independent_choices':     3
			'all_retained_view_ok':    2
			'all_retained_view_none':  2
			'discarded_view_ok':       2
			'discarded_view_none':     2
			'view_plain':              2
			'view_option':             2
			'view_propagated':         2
			'view_fallback':           2
			'named_choices':           8
			'repeated_temporary':      2
			'repeated_discarded':      2
			'repeated_optional':       2
			'nested_aliases':          4
			'branch_fallback_owned':   2
			'branch_fallback_literal': 0
			'temporary_aliases':       2
			'fallback_calls':          4
			'literals':                0
			'borrowed_fields':         3
			'result_ignored':          3
			'result_retained':         3
			'propagated':              3
			'option_ignored':          3
			'fallback':                3
			'all_ignored':             3
			'borrowed':                4
			'borrowed_ignored':        4
			'borrowed_option_ok':      4
			'borrowed_option_none':    4
			'borrowed_fallback':       6
			'escaped':                 3
		} {
			assert out.output.contains('BEGIN ${region}\n'), out.output
			assert out.output.contains('END ${region}\n'), out.output
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

fn test_autofree_rejects_ambiguous_temporary_tuple_owners() {
	root := os.join_path(os.vtmp_dir(), 'autofree_multi_return_ambiguous_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn choose(a string, b string, first bool) (string, string) {\n if first { return a, b }\n return b, a\n}\nfn main() {\n a, b := choose('a'.repeat(3), 'b'.repeat(3), true)\n assert a.len + b.len == 6\n}\n")!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...mode, '-o', os.join_path(root, 'main'), source])
		assert out.exit_code != 0
		assert out.output.contains('cannot infer ownership of ambiguous multi-return temporary aliases'), out.output
	}
}

fn test_autofree_tuple_temporary_does_not_inherit_a_shadowed_function_contract() {
	root := os.join_path(os.vtmp_dir(), 'autofree_multi_return_callback_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn forward(s string) string { return s }\nfn callback(s string) string { return s.clone() }\nfn pair(a string, b string) (string, string) { return a, b }\nfn use_callback(callback fn (string) string) {\n original := 'owned'.clone()\n a, b := pair(callback(original), 'other'.clone())\n assert a == original\n assert b == 'other'\n}\nfn main() { use_callback(forward) }\n")!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...mode, '-o', os.join_path(root, 'main'), source])
		assert out.exit_code != 0
		assert out.output.contains('cannot infer ownership of a multi-return temporary argument'), out.output
	}
}

fn test_autofree_rejects_unproven_multi_return_aliases() {
	root := os.join_path(os.vtmp_dir(), 'autofree_multi_return_provenance_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	for name, program in {
		'callback': r"fn forward(source string) (string, int) { return source, 0 }
fn callback(source string) (string, int) { return source.clone(), 0 }
fn use_callback(callback fn (string) (string, int)) {
 source := 's'.repeat(3)
 value, _ := callback(source)
 assert value == 'sss'
 assert source == 'sss'
}
fn main() { use_callback(forward) }
"
		'string':   r"fn choose(source string, make_copy bool) (string, int) {
 if make_copy { return source.clone(), 0 }
 return source, 0
}
fn main() {
 source := 's'.repeat(3)
 for make_copy in [true, false] {
  value, _ := choose(source, make_copy)
  assert value == 'sss'
 }
 assert source == 'sss'
}
"
		'struct':   r"struct Payload { name string }
fn choose(source Payload, make_copy bool) (Payload, int) {
 if make_copy { return Payload{source.name.clone()}, 0 }
 return source, 0
}
fn main() {
 source := Payload{'s'.repeat(3)}
 for make_copy in [true, false] {
  value, _ := choose(source, make_copy)
  assert value.name == 'sss'
 }
 assert source.name == 'sss'
}
"
		'shadow':   r"struct Payload { name string }
fn choose(source Payload, make_copy bool) (Payload, int) {
 if make_copy {
  source := Payload{'fresh'.clone()}
  return source, 0
 }
 return source, 0
}
fn main() {
 source := Payload{'s'.repeat(3)}
 for make_copy in [true, false] {
  value, _ := choose(source, make_copy)
  assert value.name.len > 0
 }
 assert source.name == 'sss'
}
"
	} {
		os.write_file(source, program)!
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
				'-gc', 'none', ...mode, '-o', os.join_path(root, 'main'), source])
			assert out.exit_code != 0, '${name} ${mode}: ${out.output}'
			assert out.output.contains('cannot infer independent ownership'), '${name} ${mode}: ${out.output}'
		}
	}
}
