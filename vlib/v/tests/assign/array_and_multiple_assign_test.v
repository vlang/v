import math
import math.vec

type Vec4 = vec.Vec4[f32]

fn (v Vec4) to_array() [4]f32 {
	return [v.x, v.y, v.z, v.w]!
}

fn test_array_fixed_init_with_call() {
	v := Vec4{1, 2, 3, 4}
	_ := [
		v.to_array(),
	]!
	u := [
		v.to_array(),
	]!
	assert u[0][0] == f32(1)
	assert u[0][1] == f32(2)
	assert u[0][2] == f32(3)
	assert u[0][3] == f32(4)
}

fn test_assign_map_value_of_fixed_array() {
	mut m := map[string][2]f64{}

	m['A'] = [1.1, 2.2]!
	m['B'] = [0.1, 0.2]!

	mut arr := m['A']
	println(arr)
	assert '${arr}' == '[1.1, 2.2]'

	arr = m['B']
	println(arr)
	assert '${arr}' == '[0.1, 0.2]'

	arr = m['C']
	println(arr)
	assert '${arr}' == '[0.0, 0.0]'
}

union Convertor {
	su8_array_p  [20]u8
	sint_array_p [5]i32
}

fn test_assign_fixed_array_from_union() {
	a := [1, 2, 3, 4, 5]!
	p := voidptr(unsafe { &Convertor(&a[0]) })
	c := unsafe { &Convertor(p).su8_array_p }
	dump(a)
	dump(p)
	dump(c)
	assert a == [1, 2, 3, 4, 5]!
	assert p != 0
	$if little_endian {
		$if new_int ?&& x64 {
			assert c == [u8(1), 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 3, 0, 0, 0]!
		} $else {
			assert c == [u8(1), 0, 0, 0, 2, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 0, 5, 0, 0, 0]!
		}
	}
	$if big_endian {
		$if new_int ?&& x64 {
			assert c == [u8(0), 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0]!
		} $else {
			assert c == [u8(0), 0, 0, 1, 0, 0, 0, 2, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 0, 5]!
		}
	}
}

// Like V1, the `array2 = array1.clone()` diagnostic is limited to plain array
// types; values of an array type alias may be assigned directly.
struct SumItem {
	value f64
}

type SumItems = []SumItem

struct SumHolder {
mut:
	items SumItems
}

fn doubled(rounds int) SumItems {
	mut values := SumItems{
		len: 1
	}
	values[0] = SumItem{1}
	for _ in 0 .. rounds {
		mut temp := SumItems{}
		for item in values {
			temp << SumItem{item.value * 2}
		}
		values = temp
	}
	return values
}

fn test_array_alias_assign_without_clone() {
	assert doubled(3)[0].value == 8
	holder := SumHolder{
		items: [SumItem{3}]
	}
	mut items := holder.items
	items << SumItem{4}
	assert items.len == 2
	assert holder.items.len == 1
}

fn test_assign_array_of_aliases() {
	mut arr := [u8(1), 2, 3]
	arr = [u8(4), 5, 6]

	println(arr)
	assert arr.len == 3
	assert arr[0] == 4
	assert arr[1] == 5
	assert arr[2] == 6
}

@[heap]
struct Demo {
	a string
}

fn test_assign_pointer_from_mutable_iteration() {
	mut rl := [&Demo{'A'}]

	assert rl[0].a == 'A'

	mut p := &Demo{}
	for mut e in rl {
		p = e
	}

	assert p.a == 'A'

	for i in 0 .. rl.len {
		mut e := rl[i]
		p = e
	}

	assert p.a == 'A'
}

type Addr = [4]u8

fn test_assign_option_of_fixed_array() {
	mut addr := ?Addr(none)
	addr = Addr([u8(1), 2, 3, 4]!)
	println(addr)
	assert '${addr}' == 'Option(Addr([1, 2, 3, 4]))'
}

fn make_fixed_array() [2][3]u8 {
	return [[u8(1), 2, 3]!, [u8(4), 5, 6]!]!
}

struct FixedArrayOptions {
mut:
	one_dimensional ?[4]u8
	two_dimensional ?[2][3]u8
}

fn test_assign_fixed_array_values_to_option_fields() {
	mut options := FixedArrayOptions{}
	value := [u8(7), 8, 9, 10]!
	options.one_dimensional = value
	options.two_dimensional = make_fixed_array()
	assert options.one_dimensional? == [u8(7), 8, 9, 10]!
	assert options.two_dimensional? == [[u8(1), 2, 3]!, [u8(4), 5, 6]!]!
}

fn make_option() ?string {
	return none
}

fn test_assign_option_of_array_index() {
	arr := [make_option()]
	unwrapped := arr[99] or { 'unknown' } // <- out of bounds access!
	assert '${unwrapped}' == 'unknown'
}

struct Foo {
mut:
	bar ?fn (string) string
}

fn test_assign_option_of_struct_fntype_field() {
	mut foo := Foo{}
	foo.bar = fn (s string) string {
		return s
	}
	if ff := foo.bar {
		ret := ff('hello')
		println(ret)
		assert ret == 'hello'
	}
}

fn test_inline_array_index_assign_uses_full_expression() {
	mut ram := []u8{len: 0x10000}
	rom := [u8(0x00), 0x12, 0x00, 0x00]
	pc := 0
	value := u8(0x0f)

	address := u16(rom[pc + 2]) << 8 | u16(rom[pc + 1])
	ram[address] = value
	assert ram[0x0012] == value
	assert ram[0] == 0

	mut ram2 := []u8{len: 0x10000}
	ram2[u16(rom[pc + 2]) << 8 | u16(rom[pc + 1])] = value
	assert ram2[0x0012] == value
	assert ram2[0] == 0
}

fn test_inline_fixed_array_index_assign_uses_full_expression() {
	mut ram := [0x10000]u8{}
	rom := [u8(0x00), 0x12, 0x00, 0x00]!
	pc := 0
	value := u8(0x0f)

	address := u16(rom[pc + 2]) << 8 | u16(rom[pc + 1])
	ram[address] = value
	assert ram[0x0012] == value
	assert ram[0] == 0

	mut ram2 := [0x10000]u8{}
	ram2[u16(rom[pc + 2]) << 8 | u16(rom[pc + 1])] = value
	assert ram2[0x0012] == value
	assert ram2[0] == 0
}

struct MemoryState {
mut:
	a   u8
	pc  int
	ram [0x10000]u8
	rom [4]u8
}

fn (mut state MemoryState) write_with_temp() {
	address := u16(state.rom[state.pc + 2]) << 8 | u16(state.rom[state.pc + 1])
	state.ram[address] = state.a
}

fn (mut state MemoryState) write_inline() {
	state.ram[u16(state.rom[state.pc + 2]) << 8 | u16(state.rom[state.pc + 1])] = state.a
}

fn test_inline_struct_fixed_array_index_assign_uses_full_expression() {
	mut temp_state := MemoryState{
		a:   0x0f
		pc:  0
		rom: [u8(0x00), 0x12, 0x00, 0x00]!
	}
	temp_state.write_with_temp()
	assert temp_state.ram[0x0012] == temp_state.a
	assert temp_state.ram[0] == 0

	mut inline_state := MemoryState{
		a:   0x0f
		pc:  0
		rom: [u8(0x00), 0x12, 0x00, 0x00]!
	}
	inline_state.write_inline()
	assert inline_state.ram[0x0012] == inline_state.a
	assert inline_state.ram[0] == 0
}

fn round(a int, b int, c int) (int, int, int) {
	mut ax := a
	mut bx := b
	mut cx := c

	ax += bx
	bx ^= cx
	cx -= 1

	return ax, bx, cx
}

fn round_assignment(mut res []int) {
	_ = res[2]
	res[0], res[1], res[2] = round(res[0], res[1], res[2])
}

fn test_multiple_assign_array_index() {
	mut a := []int{len: 3}
	round_assignment(mut a)

	println(a)
	assert a == [0, 0, -1]
}

pub type IntSlice = []int

pub fn (mut x IntSlice) swap(i int, j int) {
	x[i], x[j] = x[j], x[i]
}

fn test_cross_assign_aliased_array() {
	mut x := IntSlice([11, 22])
	println(x)
	x.swap(0, 1)
	println(x)
	assert x == IntSlice([22, 11])
}

fn test_cross_assign_fixed_array() {
	number := 5
	ans := fib(number)

	println(ans)
	assert ans == 21
}

fn fib(n int) u64 {
	if n <= 0 {
		panic('Bad number')
	}
	return match n {
		1 | 2 {
			1
		}
		else {
			mut pair := [1, 2]!
			for _ in 0 .. n {
				pair[0], pair[1] = pair[1], pair[0] + pair[1]
			}
			pair[1]
		}
	}
}

fn test_multiple_assign() {
	a, b, c := 1, 2, 3
	assert a == 1
	assert b == 2
	assert c == 3
}

fn test_multiple_assign_swap_simple() {
	mut a := 11
	mut b := 22
	a, b = b, a
	assert a == 22
	assert b == 11
}

fn test_multiple_assign_swap_complex() {
	mut a := 11
	mut b := 22
	mut c := 33
	mut d := 44
	a, b, c, d = b, a, d, c
	assert a == 22
	assert b == 11
	assert c == 44
	assert d == 33
}

fn test_multiple_assign_infix_expr() {
	mut a := 11
	mut b := 22
	mut c := 33
	a, b, c = b + 1, a * 2, c - a
	assert a == 23
	assert b == 22
	assert c == 22
}

fn test_multiple_assign_prefix_expr() {
	mut a := 11
	mut b := 22
	mut c := 33
	a, b, c = -b, -c, -a
	assert a == -22
	assert b == -33
	assert c == -11
}

fn test_multiple_assign_postfix_expr() {
	mut a := 11
	mut b := 22
	mut c := 33
	old_a, old_b, old_c := a, b, c
	a--
	b++
	c++
	a, b, c = old_b, old_c, old_a
	assert a == 22
	assert b == 33
	assert c == 11
}

fn test_multiple_assign_complex_expr() {
	mut a := 11
	mut b := 22
	mut c := 33
	old_a := a
	a++
	a, b, c = -b + 1, -c * 2, old_a
	assert a == -21
	assert b == -66
	assert c == 11
}

struct FloatFields {
mut:
	radius   f32
	rotation f32
}

fn test_multiple_assign_signed_integer_literals_to_float_fields() {
	mut fields := FloatFields{}
	fields.rotation = -90
	fields.radius, fields.rotation = 15, -90
	assert fields.radius == f32(15)
	assert fields.rotation == f32(-90)
}

const ep = 1e-14

fn agm(aa f64, gg f64) f64 {
	mut a, mut g := aa, gg
	for math.abs(a - g) > math.abs(a) * ep {
		a, g = (a + g) * .5, math.sqrt(a * g)
	}
	return a
}

fn test_cross_assign_with_parentheses() {
	ret := agm(1.0, 1.0 / math.sqrt2)
	println(ret)
	assert ret == 0.8472130847939792
}

fn test_cross_assign_with_generic_fn_call() {
	mut x := -1
	mut y := -2
	x, y = y, math.abs(x)
	println('${x} | ${y}')
	assert x == -2
	assert y == 1
}

@[heap; minify]
struct Cfg {
	id   string
	rows []int
	meta map[string]string
}

struct State {
	value int
}

struct CrudState {
	value int
}

struct Caps {}

struct Store {
mut:
	data map[string]State
}

fn (store &Store) get(id string) ?State {
	if id in store.data {
		return store.data[id]
	}
	return none
}

@[heap]
struct Window {
mut:
	store Store
}

fn resolve_a(cfg Cfg, mut _ Window) (Cfg, State, bool, Caps) {
	return cfg, State{
		value: 1
	}, true, Caps{}
}

fn resolve_b(cfg Cfg, mut _ Window) (Cfg, CrudState) {
	return cfg, CrudState{
		value: 2
	}
}

fn (mut window Window) trigger(cfg Cfg) (Cfg, State, CrudState) {
	resolved_cfg0, source_state0, has_source, _ := resolve_a(cfg, mut window)
	mut resolved_cfg := resolved_cfg0
	mut source_state := source_state0
	mut crud_state := CrudState{}
	crud_enabled := true
	if crud_enabled {
		resolved_cfg, crud_state = resolve_b(resolved_cfg, mut window)
		if has_source {
			source_state = window.store.get(resolved_cfg.id) or { source_state }
		}
	}
	return resolved_cfg, source_state, crud_state
}

fn test_tuple_reassign_to_heap_struct_local() {
	mut window := &Window{
		store: Store{
			data: {
				'x': State{
					value: 99
				}
			}
		}
	}
	resolved_cfg, source_state, crud_state := window.trigger(Cfg{
		id:   'x'
		rows: [1, 2, 3]
		meta: {
			'a': 'b'
		}
	})
	assert resolved_cfg.id == 'x'
	assert source_state.value == 99
	assert crud_state.value == 2
}
