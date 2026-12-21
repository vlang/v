import os

// `return Predicand(primary)`, where `primary` is a smartcast variant of an `if` guard
// binding of a field, clones the variant once into the new sum value. The clone uses the
// smartcast variant (a struct, or another sum type), not the declared type of `primary`.
const autofree_sum_cast_of_guard_variant_source = "module main

struct Ident {
	text string
}

struct Lit {
	n int
}

type Name = Ident | Lit

struct Paren {
	n int
}

type Primary = Name | Paren

type Predicand = Name | bool

struct Operand {
	primary ?Primary
}

fn predicand(operand Operand) !Predicand {
	if primary := operand.primary {
		match primary {
			Name {
				return Predicand(primary)
			}
			Paren {}
		}
	}
	return error('none')
}

struct Word {
	text string
}

struct Num {
	n int
}

type Term = Word | Num

type Value = Word | bool

struct Holder {
	term ?Term
}

fn value(holder Holder) !Value {
	if term := holder.term {
		match term {
			Word {
				return Value(term)
			}
			Num {}
		}
	}
	return error('none')
}

fn main() {
	operand := Operand{
		primary: Primary(Name(Ident{'x'.repeat(3)}))
	}
	holder := Holder{
		term: Term(Word{'w'.repeat(3)})
	}
	eprintln('BEGIN sum')
	for _ in 0 .. 3 {
		p := predicand(operand)!
		assert p is Name
	}
	eprintln('END sum')
	eprintln('BEGIN struct')
	for _ in 0 .. 3 {
		v := value(holder)!
		assert v is Word
	}
	eprintln('END struct')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_clones_sum_cast_of_guard_variant_once() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_of_guard_variant_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_of_guard_variant_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['sum', 'struct'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
