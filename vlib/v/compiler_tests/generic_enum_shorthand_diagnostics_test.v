import os

fn test_generic_enum_shorthand_errors_are_reported_before_c_generation() ! {
	dir := os.join_path(os.vtmp_dir(), 'generic_enum_shorthand_errors_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	os.mkdir_all(dir)!
	source := 'enum Color {
	red
	green
	blue
}

type MyColor = Color
type Any = int | Color

struct Box[T] {
	val T
}

fn id[T](x T) T {
	return x
}

fn (b Box[T]) is_green() bool {
	return b.val == .green
}

fn same_eq[T](a T) bool {
	return a == .green
}

fn same_ne[T](a T) bool {
	return a != .green
}

fn same_rev[T](a T) bool {
	return .green == a
}

fn same_paren[T](a T) bool {
	return a == (.green)
}

fn same_nope[T](a T) bool {
	return a == .nope
}

fn has_in[T](a T) bool {
	return a in [.green, .red]
}

fn has_in_fixed[T](a T) bool {
	return a in [.green, .red]!
}

fn has_in_nope[T](a T) bool {
	return a in [.green, .nope]
}

fn left_in_arr[T](a []T) bool {
	return .green in a
}

fn left_in_map[T](m map[T]int) bool {
	return .green in m
}

fn match_green[T](a T) bool {
	return match a {
		.green { true }
		else { false }
	}
}

fn match_nope[T](a T) bool {
	return match a {
		.nope { true }
		else { false }
	}
}

fn match_idx[T](a []T) bool {
	return match a[0] {
		.green { true }
		else { false }
	}
}

fn match_idx_nope[T](a []T) bool {
	return match a[0] {
		.nope { true }
		else { false }
	}
}

fn match_add[T](a T) bool {
	return match a + 1 {
		.green { true }
		else { false }
	}
}

fn match_range_int[T](a T) bool {
	return match a {
		.red ... .green { true }
		else { false }
	}
}

fn match_range_nope[T](a T) bool {
	return match a {
		.red ... .nope { true }
		else { false }
	}
}

fn after_val_match[T](a T) bool {
	_ = match a {
		0 { false }
		else { true }
	}
	return a == .green
}

fn outside_is[T](a T) bool {
	if a is Color {
		return true
	}
	return a == .green
}

fn narrow_non_enum[T](a T) bool {
	if a is int {
		return a == .green
	}
	return false
}

fn compound_add_eq[T](a T) bool {
	return (a + 1) == .green
}

fn compound_str_eq[T](a T) bool {
	return a.str() == .green
}

fn compound_id_eq[T](a T) bool {
	return id(a) == .green
}

fn compound_box_eq[T](a T) bool {
	return Box[T]{
		val: a
	}.val == .green
}

fn compound_add_in[T](a T) bool {
	return (a + 1) in [.green, .red]
}

fn compound_id_in[T](a T) bool {
	return id(a) in [.green, .red]
}

fn main() {
	_ = same_eq(1)
	_ = same_ne(1)
	_ = same_rev(1)
	_ = same_paren(1)
	_ = same_nope(\'a\')
	_ = same_nope(Color.green)
	_ = same_nope(MyColor(Color.green))
	_ = has_in(1)
	_ = has_in(\'a\')
	_ = has_in_fixed(1)
	_ = has_in_nope(Color.green)
	_ = left_in_arr([1, 2])
	_ = left_in_map({1: 2})
	_ = match_green(1)
	_ = match_green(?int(1))
	_ = match_nope(Color.green)
	_ = match_idx([1, 2])
	_ = match_idx_nope([Color.green])
	_ = match_add(0)
	_ = match_range_int(1)
	_ = match_range_nope(Color.green)
	_ = after_val_match(1)
	_ = outside_is(Any(1))
	_ = narrow_non_enum(Any(1))
	_ = compound_add_eq(0)
	_ = compound_str_eq(1)
	_ = compound_id_eq(1)
	_ = compound_box_eq(1)
	_ = compound_add_in(0)
	_ = compound_id_in(1)
	b := Box[int]{
		val: 1
	}
	_ = b.is_green()
}
'
	main_file := os.join_path(dir, 'main.v')
	os.write_file(main_file, source)!
	expected := [
		'23:14: error: expected type is not an enum (`int`)',
		'27:14: error: expected type is not an enum (`int`)',
		'31:9: error: expected type is not an enum (`int`)',
		'35:15: error: expected type is not an enum (`int`)',
		'39:14: error: expected type is not an enum (`string`)',
		'39:14: error: unknown enum field `nope` for `Color`',
		'43:15: error: expected type is not an enum (`int`)',
		'43:23: error: expected type is not an enum (`int`)',
		'43:15: error: expected type is not an enum (`string`)',
		'43:23: error: expected type is not an enum (`string`)',
		'47:15: error: expected type is not an enum (`int`)',
		'47:23: error: expected type is not an enum (`int`)',
		'51:23: error: unknown enum field `nope` for `Color`',
		'55:9: error: expected type is not an enum (`int`)',
		'59:9: error: expected type is not an enum (`int`)',
		'64:3: error: expected type is not an enum (`int`)',
		'64:3: error: `match` expression with Option type only checks against `none`, to match its value you must unwrap it first `var?`',
		'71:3: error: unknown enum field `nope` for `Color`',
		'78:3: error: expected type is not an enum (`int`)',
		'85:3: error: unknown enum field `nope` for `Color`',
		'92:3: error: expected type is not an enum (`int`)',
		'99:3: error: expected type is not an enum (`int`)',
		'99:12: error: expected type is not an enum (`int`)',
		'106:12: error: unknown enum field `nope` for `Color`',
		'116:14: error: expected type is not an enum (`int`)',
		'123:14: error: expected type is not an enum (`Any`)',
		'128:15: error: expected type is not an enum (`int`)',
		'134:20: error: expected type is not an enum (`int`)',
		'138:20: error: expected type is not an enum (`string`)',
		'142:18: error: expected type is not an enum (`int`)',
		'148:11: error: expected type is not an enum (`int`)',
		'152:21: error: expected type is not an enum (`int`)',
		'152:29: error: expected type is not an enum (`int`)',
		'156:19: error: expected type is not an enum (`int`)',
		'156:27: error: expected type is not an enum (`int`)',
		'19:18: error: expected type is not an enum (`int`)',
	]
	modes := [['-check'], ['-no-parallel', '-check'], []string{}, ['-cc', 'gcc']]
	mut jobs := []thread os.Result{cap: modes.len}
	for i, flags in modes {
		jobs << spawn os.exec([@VEXE, '-nocolor', '-message-limit', '100', ...flags, '-o',
			os.join_path(dir, 'program_${i}'), main_file])
	}
	for result in jobs.wait() {
		assert result.exit_code == 1, result.output
		assert !result.output.contains('C compilation'), result.output
		actual := result.output.split_into_lines().filter(it.contains(': error: ')).map(os.file_name(it).all_after(':'))
		assert actual == expected, result.output
	}
}

fn test_generic_enum_shorthand_valid_instantiations_succeed() ! {
	dir := os.join_path(os.vtmp_dir(), 'generic_enum_shorthand_valid_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	os.mkdir_all(dir)!
	source := 'enum Color {
	red
	green
}

enum Small as u8 {
	a
	b
}

@[flag]
enum Perm {
	read
	write
}

type MyColor = Color
type Any = int | Color

struct Box[T] {
	val T
}

struct Holder {
	c Color
	n int
}

fn id[T](x T) T {
	return x
}

fn (b Box[T]) is_green() bool {
	return b.val == .green
}

fn same_eq[T](a T) bool {
	return a == .green
}

fn same_ne[T](a T) bool {
	return a != .red
}

fn same_rev[T](a T) bool {
	return .green == a
}

fn same_paren[T](a T) bool {
	return a == (.green)
}

fn same_id[T](a T) bool {
	return id(a) == .green
}

fn has_in[T](a T) bool {
	return a in [.green, .red]
}

fn has_in_fixed[T](a T) bool {
	return a in [.green, .red]!
}

fn left_in_arr[T](a []T) bool {
	return .green in a
}

fn left_in_map[T](m map[T]int) bool {
	return .green in m
}

fn match_green[T](a T) bool {
	return match a {
		.green { true }
		else { false }
	}
}

fn match_idx_green[T](a []T) bool {
	return match a[0] {
		.green { true }
		else { false }
	}
}

fn match_opt_none[T](a ?T) bool {
	return match a {
		none { true }
		else { false }
	}
}

fn match_opt_guarded[T](a ?T) bool {
	if a != none {
		return match a {
			.green { true }
			else { false }
		}
	}
	return false
}

fn guarded_comptime[T](a T) bool {
	\$if T is \$enum {
		return a == .green
	}
	return false
}

fn guarded_comptime_color[T](a T) bool {
	\$if T is Color {
		return a == .green
	}
	return false
}

fn guarded_comptime_for[T](s T) bool {
	\$for f in T.fields {
		\$if f.typ is Color {
			if s.\$(f.name) == .green {
				return true
			}
		}
	}
	return false
}

fn guarded_sumtype[T](a T) bool {
	if a is Color {
		return a == .green
	}
	return false
}

fn guarded_match_sumtype[T](a T) bool {
	return match a {
		Color { a == .green }
		else { false }
	}
}

fn opt_array_enum[T](a T) []?T {
	_ = a
	return [.green, none]
}

fn check_small[T](a T) bool {
	return a == .b && a in [.a, .b]
}

fn check_flag[T](a T) bool {
	return a == .read && a in [.read, .write]
}

fn main() {
	assert same_eq(Color.green)
	assert !same_eq(Color.red)
	assert same_ne(Color.green)
	assert same_rev(Color.green)
	assert same_paren(Color.green)
	assert same_id(Color.green)
	assert same_eq(MyColor(Color.green))
	assert has_in(Color.green)
	assert has_in(MyColor(Color.green))
	assert has_in_fixed(Color.green)
	assert left_in_arr([Color.red, Color.green])
	assert left_in_map({Color.green: 1})
	assert match_green(Color.green)
	assert !match_green(Color.red)
	assert match_idx_green([Color.green])
	assert match_opt_none(?Color(none))
	assert !match_opt_none(?Color(.green))
	assert match_opt_guarded(?Color(.green))
	assert !match_opt_guarded(?Color(none))
	assert Box[Color]{val: .green}.is_green()
	assert !guarded_comptime(1)
	assert guarded_comptime(Color.green)
	assert !guarded_comptime_color(1)
	assert guarded_comptime_color(Color.green)
	assert guarded_comptime_for(Holder{c: .green, n: 1})
	assert !guarded_comptime_for(Holder{c: .red, n: 1})
	assert !guarded_sumtype(Any(1))
	assert guarded_sumtype(Any(Color.green))
	assert !guarded_match_sumtype(Any(1))
	assert guarded_match_sumtype(Any(Color.green))
	assert opt_array_enum(Color.green).len == 2
	assert check_small(Small.b)
	assert check_flag(Perm.read)
}
'
	main_file := os.join_path(dir, 'main.v')
	os.write_file(main_file, source)!
	for flags in [[]string{}, ['-cc', 'gcc']] {
		result := os.exec([@VEXE, '-nocolor', ...flags, 'run', main_file])
		assert result.exit_code == 0, result.output
	}
}
