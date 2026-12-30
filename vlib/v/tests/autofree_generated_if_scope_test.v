import os

// An `if` that only the compiler makes does not end a scope of the source, so it frees nothing.
const autofree_generated_if_scope_source = "struct Cat {
	name string
}

struct Dog {
	name string
}

type Animal = Cat | Dog

interface Named {
	name string
}

fn text(n int) string {
	return 't'.repeat(n)
}

// The `if` that finds the name of the animal is inside the scope of `words`.
fn shared_field(animal Animal, n int) string {
	words := [text(n)]
	return words[0] + animal.name
}

fn interface_field(animal Named, n int) string {
	words := [text(n)]
	return words[0] + animal.name
}

fn type_name(animal Animal, n int) string {
	words := [text(n)]
	return words[0] + animal.type_name()
}

// The locals of the branches have the same name, but not the same type.
fn printed(animal Animal, n int) string {
	match n {
		1 {
			word := text(n)
			return '\${word} \${animal}'
		}
		else {
			word := [text(n)]
			return '\${word} \${animal}'
		}
	}
}

fn negative_index(list []string, n int) string {
	words := [text(n)]
	last := list#[-1..]
	return '\${words} \${last}'
}

fn find(n int) ?Cat {
	if n == 0 {
		return none
	}
	return Cat{text(n)}
}

fn converted(n int) ?Animal {
	words := [text(n)]
	if words[0].len > 5 {
		return Dog{'big'}
	}
	return find(n)
}

fn use_shared(cat Animal) {
	s := shared_field(cat, 3)
	assert s == 'tttcc'
}

fn use_type_name(cat Animal) {
	s := type_name(cat, 3)
	assert s == 'tttCat'
}

fn main() {
	n := 2
	cat := Animal(Cat{'c'.repeat(n)})
	dog := Animal(Dog{'d'.repeat(n)})
	eprintln('BEGIN shared')
	use_shared(cat)
	eprintln('END shared')
	eprintln('BEGIN type_name')
	use_type_name(cat)
	eprintln('END type_name')
	assert shared_field(dog, 1) == 'tdd'
	assert interface_field(Named(Dog{'d'.repeat(n)}), 1) == 'tdd'
	one := printed(cat, 1)
	assert one.starts_with('t Animal(Cat{') && one.contains('cc')
	two := printed(dog, 2)
	assert two.contains('tt') && two.contains('Animal(Dog{') && two.contains('dd')
	last := negative_index(['a', 'b'.repeat(n)], 1)
	assert last.contains('t') && last.contains('bb')
	big := converted(6) or { panic('none') }
	small := converted(1) or { panic('none') }
	assert big.name + small.name == 'bigt'
	assert converted(0) == none
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_generated_if_scope() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generated_if_scope_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generated_if_scope_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['shared', 'type_name'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
