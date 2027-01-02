import os

// A return in a match branch for several types frees the locals for each of the types.
const autofree_match_several_types_source = "struct Cat {
	name string
}

struct Dog {
	name string
}

struct Fish {
	name string
}

type Animal = Cat | Dog | Fish

fn double(text string) string {
	return text.repeat(2)
}

fn new_animals() []Animal {
	return [Animal(Cat{double('c')}), Dog{double('d')}, Fish{double('f')}]
}

fn length(animal Animal) int {
	match animal {
		Cat, Dog {
			label := animal.name + '!'
			return label.len
		}
		Fish {
			return 0
		}
	}
}

fn first_long(animal Animal) string {
	copied := animal
	match copied {
		Cat, Dog, Fish {
			label := copied.name + '?'
			for i in 0 .. 3 {
				next := label + '-'
				if i == 1 {
					return next
				}
			}
			return label
		}
	}
}

fn check(animal Animal) !int {
	copied := animal
	match copied {
		Cat, Dog { return error('no fish') }
		Fish { return copied.name.len }
	}
}

fn use_length(animals []Animal) {
	mut total := 0
	for animal in animals {
		total += length(animal)
	}
	assert total == 6
}

fn use_first_long(animals []Animal) {
	for animal in animals {
		text := first_long(animal)
		assert text.len == 4 && text.ends_with('?-')
	}
}

fn use_check(animals []Animal) {
	mut total := 0
	for animal in animals {
		total += check(animal) or { 10 }
	}
	assert total == 22
}

fn main() {
	animals := new_animals()
	eprintln('BEGIN length')
	use_length(animals)
	eprintln('END length')
	eprintln('BEGIN loop')
	use_first_long(animals)
	eprintln('END loop')
	eprintln('BEGIN check')
	use_check(animals)
	eprintln('END check')
	println('ok')
}
"

// The type of a local can differ between the types of a branch. A return frees what the local
// owns for the type of its own copy of the body.
const autofree_match_field_types_source = "struct Cat {
	name string
	val  string
}

struct Dog {
	val  int
	name string
}

struct Cow {
	pad  int
	name string
	val  []string
}

struct Hen {
	pad  f64
	val  []int
	name string
}

type Number = Cat | Dog
type Text = Cat | Cow
type List = Cow | Hen
type Any = Cat | Cow | Hen

fn number_last(number Number) string {
	copied := number
	match copied {
		Cat, Dog {
			v := copied.val
			return '\${v}!'
		}
	}
}

fn text_last(number Number) string {
	copied := number
	match copied {
		Dog, Cat {
			v := copied.val
			return '\${v}!'
		}
	}
}

fn array_last(text Text) int {
	match text {
		Cat, Cow {
			v := text.val
			return v.len
		}
	}
}

fn array_first(text Text) int {
	match text {
		Cow, Cat {
			v := text.val
			return v.len
		}
	}
}

fn ints_last(list List) int {
	match list {
		Cow, Hen {
			v := list.val
			return v.len
		}
	}
}

fn ints_first(list List) int {
	match list {
		Hen, Cow {
			v := list.val
			return v.len
		}
	}
}

fn nested(outer Any, inner Text) int {
	match outer {
		Cat, Cow, Hen {
			v := outer.val
			match inner {
				Cow, Cat {
					w := inner.val
					if v.len == w.len {
						return 0
					}
					return v.len * 10 + w.len
				}
			}
		}
	}
}

fn returned_match(any Any) int {
	return match any {
		Cat, Cow, Hen {
			v := any.val
			if v.len > 2 {
				return v.len * 10
			}
			v.len
		}
	}
}

struct Borrowed {
	name string
	p    &string
}

struct Owned {
	name string
}

struct Copied {
	pad int
	p   string
}

type Label = Borrowed | Owned
type Field = Borrowed | Copied

fn (b &Borrowed) label() &string {
	return b.p
}

fn (o &Owned) label() &string {
	s := o.name + 'x'
	return &s
}

// The result of a call can also have another type for each type of the branch.
fn (c &Cat) make() []string {
	return [c.name]
}

fn (c &Cow) make() []string {
	return [c.name]
}

fn (h &Hen) make() []int {
	return h.val.clone()
}

fn made_len(any Any) int {
	match any {
		Cat, Hen, Cow {
			made := any.make()
			return made.len
		}
	}
}

fn label_len(label Label) int {
	match label {
		Borrowed, Owned {
			v := label.label()
			return v.len
		}
	}
}

fn field_len(field Field) int {
	match field {
		Copied, Borrowed {
			v := field.p
			return v.len
		}
	}
}

fn use_numbers(cat Number, dog Number) {
	assert number_last(cat) == 'aa!'
	assert number_last(dog) == '7!'
	assert text_last(cat) == 'aa!'
	assert text_last(dog) == '7!'
}

fn use_arrays(cat Text, cow Text, cow_list List, hen List) {
	assert array_last(cat) == 2
	assert array_last(cow) == 1
	assert array_first(cat) == 2
	assert array_first(cow) == 1
	assert ints_last(cow_list) == 1
	assert ints_last(hen) == 3
	assert ints_first(cow_list) == 1
	assert ints_first(hen) == 3
}

fn use_nested(outers []Any, inners []Text) {
	mut total := 0
	for outer in outers {
		for inner in inners {
			total = total * 100 + nested(outer, inner)
		}
	}
	assert total == 2112003231
}

fn use_returned_match(anys []Any) {
	mut total := 0
	for any in anys {
		total = total * 100 + returned_match(any)
	}
	assert total == 20130
}

fn use_made(anys []Any) {
	mut total := 0
	for any in anys {
		total = total * 10 + made_len(any)
	}
	assert total == 113
}

fn new_cat() Cat {
	return Cat{'c'.repeat(2), 'a'.repeat(2)}
}

fn new_cow() Cow {
	return Cow{1, 'w'.repeat(2), ['b'.repeat(2)]}
}

fn new_hen() Hen {
	return Hen{1.5, [1, 2, 3], 'h'.repeat(2)}
}

fn main() {
	number_cat := Number(new_cat())
	number_dog := Number(Dog{7, 'd'.repeat(2)})
	text_cat := Text(new_cat())
	text_cow := Text(new_cow())
	list_cow := List(new_cow())
	list_hen := List(new_hen())
	anys := [Any(new_cat()), new_cow(), new_hen()]
	texts := [Text(new_cat()), new_cow()]
	eprintln('BEGIN numbers')
	use_numbers(number_cat, number_dog)
	eprintln('END numbers')
	eprintln('BEGIN arrays')
	use_arrays(text_cat, text_cow, list_cow, list_hen)
	eprintln('END arrays')
	eprintln('BEGIN nested')
	use_nested(anys, texts)
	eprintln('END nested')
	eprintln('BEGIN returned')
	use_returned_match(anys)
	eprintln('END returned')
	eprintln('BEGIN made')
	use_made(anys)
	eprintln('END made')
	text := 'k'.repeat(3)
	borrowed := Label(Borrowed{'b'.repeat(2), &text})
	assert label_len(borrowed) == 3
	assert label_len(borrowed) == 3
	assert label_len(Label(Owned{'o'.repeat(2)})) == 3
	field := Field(Borrowed{'b'.repeat(2), &text})
	assert field_len(field) == 3
	assert field_len(field) == 3
	assert field_len(Field(Copied{1, 'p'.repeat(4)})) == 4
	assert text == 'kkk'
	println('ok')
}
"

// Under `-ownership` a return calls `drop()` for the locals of its own type only.
const ownership_match_several_types_source = "struct Res implements Drop {
	text string
}

fn (mut r Res) drop() {
	println('drop \${r.text}')
}

struct Cat {
	name string
}

struct Dog {
	age  int
	name string
}

struct Cow {
	a    f64
	b    int
	name string
}

type Animal = Cat | Dog | Cow

fn (c &Cat) make() Res {
	return Res{'cat \${c.name}'}
}

fn (d &Dog) make() int {
	return d.age
}

fn (c &Cow) make() Res {
	return Res{'cow \${c.name}'}
}

fn first(animal &Animal) int {
	outer := Res{'outer'}
	match animal {
		Cat, Dog, Cow {
			made := animal.make()
			local := Res{'local \${animal.name}'}
			if animal.name.len > 1 {
				return 1
			}
			return 2
		}
	}
}

fn nested(animal &Animal, other &Animal) int {
	match animal {
		Cow, Dog {
			made := animal.make()
			match other {
				Cat, Dog {
					inner := other.make()
					return 1
				}
				Cow {
					return 2
				}
			}
		}
		Cat {
			return 3
		}
	}
}

fn main() {
	cat := Animal(Cat{'x'})
	dog := Animal(Dog{3, 'yy'})
	cow := Animal(Cow{1.5, 2, 'z'})
	println(first(&cat))
	println(first(&dog))
	println(first(&cow))
	println('nested')
	println(nested(&cow, &cat))
	println(nested(&cow, &dog))
	println(nested(&dog, &cat))
	println(nested(&dog, &dog))
	println(nested(&cow, &cow))
}
"

// The drops of each call, then its result.
const ownership_match_several_types_output = ['drop local x', 'drop cat x', 'drop outer', '2',
	'drop local yy', 'drop outer', '1', 'drop local z', 'drop cow z', 'drop outer', '2', 'nested',
	'drop cat x', 'drop cow z', '1', 'drop cow z', '1', 'drop cat x', '1', '1', 'drop cow z', '2']

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn check_autofree_regions(name string, text string, regions []string) {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, text) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for region_name in regions {
			r := region(out.output, region_name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${region_name}: ${out.output}'
		}
	}
}

fn test_autofree_match_several_types() {
	check_autofree_regions('autofree_match_several_types', autofree_match_several_types_source, [
		'length',
		'loop',
		'check',
	])
}

fn test_autofree_match_several_types_with_different_field_types() {
	check_autofree_regions('autofree_match_field_types', autofree_match_field_types_source, [
		'numbers',
		'arrays',
		'nested',
		'returned',
		'made',
	])
}

fn test_ownership_match_several_types() {
	root := os.join_path(os.vtmp_dir(), 'ownership_match_several_types_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, ownership_match_several_types_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-ownership', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		lines := out.output.split_into_lines()
		drops := lines[lines.index('drop local x')..]
		assert drops == ownership_match_several_types_output, out.output
	}
}
