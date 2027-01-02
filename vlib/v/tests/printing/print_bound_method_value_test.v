struct BoundMethodFoo {
	a int
}

type MyStringAlias = string
type MyOverridingStr = string
type MyIntAlias = int
type MyArrayAlias = []int
type MyMapAlias = map[string]int
type StrOrInt = int | string

fn (m MyOverridingStr) to_upper(n int) int {
	return n
}

fn (m MyOverridingStr) custom() int {
	return 42
}

fn make_sample_string() string {
	return 'a'
}

fn generic_method_value_str[T](v T) string {
	println(v.str)
	return '${v.str}'
}

fn show_bound_method_value[T](v T) string {
	println(v)
	return '${v}'
}

fn test_print_string_bound_method_value() {
	x := 'a'
	f := x.to_upper
	println(x.to_upper)
	print(x.to_upper)
	println('')
	eprintln(x.to_upper)
	eprint(x.to_upper)
	eprintln('')
	assert dump(x.to_upper)() == 'A'

	assert '${x.to_upper}' == 'fn () string'
	assert '${x.to_upper}' == '${f}'
	assert x.to_upper.str() == 'fn () string'
	assert x.to_upper.str() == f.str()
	assert '${x.to_upper:15}' == '   fn () string'
	assert '${(x.to_upper)}' == 'fn () string'
	println((x.to_upper))

	println(x.contains)
	assert '${x.contains}' == 'fn (string) bool'
	assert x.contains.str() == 'fn (string) bool'
	println(x.split)
	assert '${x.split}' == 'fn (string) []string'
	println(x.replace)
	assert '${x.replace}' == 'fn (string, string) string'

	println('a'.to_upper)
	assert '${'a'.to_upper}' == 'fn () string'
	assert 'a'.to_upper.str() == 'fn () string'

	p := &x
	println(p.to_upper)
	assert '${p.to_upper}' == 'fn () string'
	assert p.to_upper.str() == 'fn () string'

	println(make_sample_string().to_upper)
	assert '${make_sample_string().to_upper}' == 'fn () string'
	assert make_sample_string().to_upper.str() == 'fn () string'

	mut mx := 'a'
	println(mx.to_upper)
	assert '${mx.to_upper}' == 'fn () string'
	mx = 'b'
	assert mx == 'b'

	v := StrOrInt('a')
	if v is string {
		println(v.to_upper)
		assert '${v.to_upper}' == 'fn () string'
		assert v.to_upper.str() == 'fn () string'
	}
}

fn test_print_typeof_bound_method_value() {
	println(typeof[BoundMethodFoo]().fields)
	print(typeof[BoundMethodFoo]().fields)
	println('')
	eprintln(typeof[BoundMethodFoo]().fields)
	eprint(typeof[BoundMethodFoo]().fields)
	eprintln('')
	assert dump(typeof[BoundMethodFoo]().fields)() == ['BoundMethodFoo']

	f := typeof[BoundMethodFoo]().fields
	assert f() == ['BoundMethodFoo']
	assert '${typeof[BoundMethodFoo]().fields}' == 'fn () []string'
	assert '${typeof[BoundMethodFoo]().fields}' == '${f}'
	assert typeof[BoundMethodFoo]().fields.str() == 'fn () []string'
	assert typeof(typeof[BoundMethodFoo]().fields).name == 'fn () []string'

	x := 'a'
	println(typeof(x).fields)
	assert '${typeof(x).fields}' == 'fn () []string'
	println(typeof(x).to_upper)
	assert '${typeof(x).to_upper}' == 'fn () string'
}

fn test_print_builtin_and_alias_bound_method_values() {
	n := 42
	println(n.str)
	assert '${n.str}' == 'fn () string'
	assert n.str.str() == 'fn () string'
	println(n.hex)
	assert '${n.hex}' == 'fn () string'

	r := `a`
	println(r.str)
	assert '${r.str}' == 'fn () string'

	b := true
	println(b.str)
	assert '${b.str}' == 'fn () string'

	fl := 1.5
	println(fl.str)
	assert '${fl.str}' == 'fn () string'

	arr := [1, 2]
	println(arr.clone)
	assert '${arr.clone}' == 'fn () array'
	assert arr.clone.str() == 'fn () array'
	dump(arr.clone)
	f_arr := arr.clone
	println(f_arr)
	assert '${f_arr}' == 'fn () array'
	println([arr.clone])
	assert '${[arr.clone]}' == '[fn () array]'
	println(if arr.len > 0 { arr.clone } else { arr.clone })
	assert show_bound_method_value(arr.clone) == 'fn () array'

	m := {
		'a': 1
	}
	println(m.keys)
	assert '${m.keys}' == 'fn () array'
	assert m.keys.str() == 'fn () array'
	dump(m.keys)
	f_map := m.keys
	println(f_map)
	assert '${f_map}' == 'fn () array'
	assert show_bound_method_value(m.keys) == 'fn () array'

	ms := MyStringAlias('a')
	println(ms.to_upper)
	assert '${ms.to_upper}' == 'fn () string'

	mi := MyIntAlias(1)
	println(mi.str)
	assert '${mi.str}' == 'fn () string'

	ma := MyArrayAlias([1, 2])
	println(ma.clone)
	assert '${ma.clone}' == 'fn () array'
	dump(ma.clone)
	f_ma := ma.clone
	println(f_ma)
	assert '${f_ma}' == 'fn () array'

	mm := MyMapAlias({
		'a': 1
	})
	println(mm.keys)
	assert '${mm.keys}' == 'fn () array'
	dump(mm.keys)
	f_mm := mm.keys
	println(f_mm)
	assert '${f_mm}' == 'fn () array'

	assert generic_method_value_str[int](1) == 'fn () string'
}

fn test_alias_override_and_multilevel_pointer_bound_method_values() {
	ms := MyOverridingStr('a')
	assert typeof(ms.to_upper).name == 'fn (int) int'
	assert '${ms.to_upper}' == 'fn (int) int'
	assert ms.to_upper.str() == 'fn (int) int'
	println(ms.to_upper)
	f := ms.to_upper
	assert f(5) == 5
	assert dump(ms.to_upper)(9) == 9
	assert (ms.to_upper)(11) == 11
	assert '${ms.to_lower}' == 'fn () string'
	assert ms.to_lower() == 'a'

	p := &ms
	pp := &p
	assert '${pp.to_upper}' == 'fn (int) int'
	assert '${pp.custom}' == 'fn () int'
	println(pp.to_upper)
	println(pp.custom)
	f_pp := pp.to_upper
	assert f_pp(7) == 7
	g_pp := pp.custom
	assert g_pp() == 42
	assert dump(pp.custom)() == 42
	assert dump(pp.to_upper)(13) == 13
}

fn test_builtin_fields_and_method_calls_preserved() {
	x := 'abc'
	assert x.len == 3
	assert typeof(x.str).name == '&u8'
	assert typeof[BoundMethodFoo]().name == 'BoundMethodFoo'
	assert typeof[BoundMethodFoo]().str() == 'BoundMethodFoo'
	assert typeof[BoundMethodFoo]().len == 'BoundMethodFoo'.len
	assert typeof(typeof[BoundMethodFoo]().str).name == '&u8'

	// Ensure array/map method calls in value branches keep concrete element types.
	items := ['x']
	mut cloned := if items.len > 0 { items.clone() } else { items.clone() }
	cloned << ['y']
	assert typeof(cloned).name == '[]string'
	assert cloned == ['x', 'y']
}
