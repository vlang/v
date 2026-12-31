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

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_match_several_types() {
	root := os.join_path(os.vtmp_dir(), 'autofree_match_several_types_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_match_several_types_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['length', 'loop', 'check'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
