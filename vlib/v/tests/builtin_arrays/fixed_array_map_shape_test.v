struct Source {
	value int
}

struct Target {
	value int
}

struct Event {
	values [2]Target
}

fn test_fixed_array_map_function_value() {
	source := [Source{1}, Source{2}]!
	event := Event{ values: source.map(fn (v Source) Target { return Target{v.value} }) }
	assert event.values[0].value == 1
	assert event.values[1].value == 2
}

type Sources = [2]Source

fn mapped_sources(source Sources) [2]string {
	return source.map(it.value.str()).map('value:' + it)
}

fn test_fixed_array_map_expression_alias_and_chain() {
	source := Sources([Source{3}, Source{4}]!)
	assert mapped_sources(source) == ['value:3', 'value:4']!
	assert source.map(it.value).filter(it > 3) == [4]
}

struct SourceFactory {
mut:
	calls int
}

fn (mut f SourceFactory) source() [2]Source {
	f.calls++
	return [Source{5}, Source{6}]!
}

fn test_fixed_array_map_evaluates_source_once() {
	mut factory := SourceFactory{}
	offset := 10
	values := factory.source().map(fn [offset] (value Source) int {
		return value.value + offset
	})
	assert values == [15, 16]!
	assert factory.calls == 1
}

fn fixed_array_element_refs(source [1]int) [1]&int {
	return source.map(&it)
}

fn test_fixed_array_map_retains_element_address() {
	refs := fixed_array_element_refs([42]!)
	assert *refs[0] == 42
}

fn identity_fixed_map_result[T](value T) T {
	return value
}

fn test_fixed_array_map_keeps_shape_during_generic_inference() {
	result := identity_fixed_map_result([1, 2]!.map(it * 2))
	assert typeof(result).name == '[2]int'
	assert result == [2, 4]!
}

fn test_array_of_fixed_array_map_filter_any_all() {
	mut db := [][2]string{}

	db << ['aaa', '111']!
	db << ['bbb', '222']!
	db << ['ccc', '333']!

	keys := db.map(it[0])

	println(keys)
	assert keys == ['aaa', 'bbb', 'ccc']

	assert db.map(it[0] == 'aaa') == [true, false, false]
	assert db.filter(it[0] == 'bbb') == [['bbb', '222']!]
	assert db.any(it[0] == 'aaa') == true
	assert db.all(it[0] == 'aaa') == false
}

type Mat4 = [16]f32

struct GameObject {
mut:
	transform Mat4
	children  []&GameObject
}

fn test_array_map_to_fixed_array() {
	mut v1 := &GameObject{}
	eprintln('children: ${v1.children.map(it.transform)}')
	assert '${v1.children.map(it.transform)}' == '[]'
}

fn test_array_map_anon_return_fixed_array() {
	lines := ['1,2', '3,4', '5,7']
	coords := lines.map(fn (line string) [2]int {
		xs, ys := line.split_once(',') or { panic('invalid input') }
		x := xs.int()
		y := ys.int()
		return [x, y]!
	})

	assert coords == [[1, 2]!, [3, 4]!, [5, 7]!]
}

fn test_fixed_array_rune_string() {
	bytes := [72, 101, 108, 108, 111]!
	assert bytes.map(|h| rune(h)).string() == 'Hello'
	assert bytes.map(rune(it)).string() == 'Hello'

	values := [`H`, `é`, `世`, `🌎`]!
	assert values.string() == 'Hé世🌎'
	assert values.map(it).string() == 'Hé世🌎'
	assert values.map(it).filter(it != `H`).string() == 'é世🌎'
	assert values.map(it).reverse().string() == '🌎世éH'
	assert values.map(it).str() == '[`H`, `é`, `世`, `🌎`]'
	assert values.string() == 'Hé世🌎'

	dynamic := [`H`, `é`, `世`, `🌎`]
	assert dynamic.string() == 'Hé世🌎'
	assert dynamic.map(it).string() == 'Hé世🌎'
}

fn test_empty_fixed_array_rune_string() {
	values := [`a`]!
	assert values[..0].string() == ''
	assert values.map(it).filter(it != `a`).string() == ''
	assert []rune{}.string() == ''
}

struct RuneSource {
mut:
	calls int
}

fn (mut source RuneSource) values() [2]int {
	source.calls++
	return [0xe9, 0x1f30e]!
}

fn test_fixed_array_rune_string_evaluates_receiver_once() {
	mut source := RuneSource{}
	assert source.values().map(rune(it)).string() == 'é🌎'
	assert source.calls == 1
}

type RunePair = [2]rune

fn (values RunePair) string() string {
	return 'custom'
}

fn test_fixed_rune_array_alias_preserves_user_method() {
	values := RunePair([`a`, `b`]!)
	assert values.string() == 'custom'
	assert values.map(it).string() == 'ab'
}
