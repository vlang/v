struct Counter {
mut:
	val int
}

// if this is called more than once, the test'll fail
fn (mut c Counter) new_arr(msg string) []int {
	if c.val > 0 {
		panic(msg)
	}
	c.val++
	return [1, 3, 2]
}

fn test_array_eval_count() {
	// `new_arr()` should only be evaluated once, not on every iteration
	mut a1 := Counter{}
	assert a1.new_arr('map() failed').map(it * 2) == [2, 6, 4]

	mut a2 := Counter{}
	assert a2.new_arr('filter() failed').filter(it < 3) == [1, 2]

	mut a3 := Counter{}
	assert a3.new_arr('any() failed').any(it == 2) == true
	a3 = Counter{}
	assert a3.new_arr('any() failed').any(it < 0) == false

	mut a4 := Counter{}
	assert a4.new_arr('all() failed').all(it > 0) == true
	a4 = Counter{}
	assert a4.new_arr('all() failed').all(it == 2) == false
}

fn opt_bool_fn() ?bool {
	return true
}

fn test_any_called_with_opt_bool_fn() ? {
	_ := [1, 2, 3].any(opt_bool_fn()?)
	assert true
}

interface Args {}

const some_strings = ['one', 'two', 'three']

// For test `gen array contains method`
fn test_array_contains_method_with_interface() {
	arg := Args('one')
	match arg {
		string {
			if arg in some_strings {
				assert true
				return
			}
		}
		else {}
	}

	assert false
}

// For test `gen string_eq method`
fn test_string_eq_method_with_interface() {
	arg := Args('three')
	match arg {
		string {
			if arg in ['one', 'two', 'three'] {
				assert true
				return
			}
		}
		else {}
	}

	assert false
}

// test deref when alias as receiver of methods
type Array = []int

pub fn (mut arr Array) alias_as_receiver_deref() []int {
	return arr.sorted(b < a)
}

fn test_alias_as_receiver_deref() {
	mut arr := Array([1, 2, 3])
	assert arr.alias_as_receiver_deref() == [3, 2, 1]
}

fn test_count_with_remainder_predicate() {
	a := []int{len: 10, init: index}
	assert a.count(it % 2) == 5

	b := [10]int{init: index}
	assert b.count(it % 2) == 5
}

fn test_zero() {
	a := []int{len: 10, init: index}
	assert a.count(it == 1000) == 0

	b := [10]int{init: index}
	assert b.count(it == 1000) == 0
}

fn test_struct() {
	struct Abc {
		x int
		y int
		z string
	}

	a := [Abc{}, Abc{1, 2, 'abc'}, Abc{100, 2, 'def'}, Abc{0, 0, 'a'}]

	assert dump(a.count(it.z.starts_with('a'))) == 2
	assert dump(a.count(it.y == 2)) == 2
	assert dump(a.count(it.z.len == 1)) == 1
	assert dump(a.count(it.z.len < 3)) == 2

	sa := ['aa', 'bb', 'ccc']
	dump(sa)
	assert dump(sa.count(it.len < 3)) == 2
	assert dump(sa.count(it == 'aa')) == 1
	assert dump(sa.count(it.len == 3)) == 1
}

fn test_prefix_predicate() {
	struct Cell {
		is_open bool
	}

	cells := [Cell{}, Cell{ is_open: true }, Cell{}]
	assert cells.count(!it.is_open) == 2
}

fn foo(mut arr []&int) {
	arr = arr.filter(it != unsafe { nil })
}

fn test_array_filter_of_fn_mut_arg() {
	mut arr := []&int{}
	foo(mut arr)
	println(arr.len)
	assert arr.len == 0
}

struct File {
	name   string
	typ    string
	is_dir bool
}

fn filter(all_files []File, interested_file File) []File {
	println(interested_file)
	return all_files.filter(fn [interested_file] (f File) bool {
		println(interested_file)
		return true
	})
}

fn test_array_filter_using_direct_closure() {
	filenames := ['one', 'two', 'three']
	files := filenames.map(fn (f string) File {
		return File{
			name:   f
			typ:    if f == 'one' {
				'file'
			} else {
				'dir'
			}
			is_dir: if f == 'one' {
				false
			} else {
				true
			}
		}
	})

	ret := filter(files, files[0])
	println(ret)
	assert ret.len == 3
	assert ret[0].name == 'one'
	assert ret[0].typ == 'file'
	assert ret[1].name == 'two'
	assert ret[1].typ == 'dir'
	assert ret[2].name == 'three'
	assert ret[2].typ == 'dir'
}

fn test_array_method_using_it_in_defer() {
	arr := ['1', '1.1', '1.2', '2', '2.1', '2.2']

	defer {
		ret := arr.filter(it.contains('1'))
		println(ret)
		assert ret == ['1', '1.1', '1.2', '2.1']
	}
}

struct MapRefShapes {
mut:
	rectangles []MapRefRectangle
}

struct MapRefRectangle {
mut:
	id     int
	square bool
}

fn (shapes MapRefShapes) get_squares() []&MapRefRectangle {
	return shapes.rectangles.filter(it.square).filter(it.id > 0).map(&it)
}

fn test_array_map_ref_it_after_filter_keeps_struct_fields() {
	mut shapes := MapRefShapes{}
	shapes.rectangles << MapRefRectangle{
		id:     1
		square: true
	}
	shapes.rectangles << MapRefRectangle{
		id:     2
		square: false
	}
	shapes.rectangles << MapRefRectangle{
		id:     3
		square: true
	}

	squares := shapes.get_squares()
	rendered := '${squares}'

	assert squares.len == 2
	assert voidptr(squares[0]) != voidptr(squares[1])
	assert squares[0].id == 1
	assert squares[0].square
	assert squares[1].id == 3
	assert squares[1].square
	assert rendered.contains('id: 1')
	assert rendered.contains('square: true')
}

interface Rect {
	width  u32
	height u32
}

struct Square {
	side   u32
	width  u32
	height u32
}

fn test_array_map_cast_to_interface() {
	squares := [Square{
		side:   5
		width:  5
		height: 5
	}]
	rects := squares.map(Rect(it))

	assert rects.str() == '[Rect(Square{
    side: 5
    width: 5
    height: 5
})]'
}

fn test_fixed_array() {
	squares := [Square{
		side:   5
		width:  5
		height: 5
	}]!
	rects := squares.map(Rect(it))
	assert rects.len == 1
	assert rects[0].width == 5
	assert rects[0].height == 5
}
