import arrays.parallel
import os

const autofree_param_update_source = r"@[heap]
struct Slot {
	v int
}

struct Expr {
	name string
	note string
	slot &Slot = unsafe { nil }
}

fn rename_expr(e Expr) Expr {
	return Expr{
		...e
		name: 'renamed'
	}
}

fn pointer_field(n int, slot &Slot) {
	x := Expr{
		name: 'n'.repeat(n)
		note: 'o'.repeat(n)
		slot: slot
	}
	y := rename_expr(x)
	assert y.name == 'renamed'
	assert y.note == 'ooo'
	assert x.name == 'nnn'
	assert x.note == 'ooo'
	assert y.slot.v == 7
}

struct Person {
	name string
	zip  ?string
}

fn rename_person(p Person, name string) Person {
	return Person{
		...p
		name: name
	}
}

fn option_field(n int) {
	x := Person{
		name: 'ann'
		zip:  'z'.repeat(n)
	}
	y := rename_person(x, 'bob')
	assert y.name == 'bob'
	assert y.zip or { '' } == 'zzz'
	assert x.name == 'ann'
	assert x.zip or { '' } == 'zzz'
}

struct Addr {
	zip ?string
}

struct Resident {
	name  string
	addrs []Addr
}

fn rename_resident(r Resident, name string) Resident {
	return Resident{
		...r
		name: name
	}
}

fn array_field(n int) {
	x := Resident{
		name:  'ann'
		addrs: [Addr{
			zip: 'z'.repeat(n)
		}]
	}
	y := rename_resident(x, 'bob')
	assert y.name == 'bob'
	assert y.addrs[0].zip or { '' } == 'zzz'
	assert x.addrs[0].zip or { '' } == 'zzz'
}

struct Col {
	name string
	slot &Slot = unsafe { nil }
}

struct Lit {
	text string
}

type Node = Col | Lit

struct Bound {
	kind string
	note string
	node Node
	args []Bound
}

fn wrap(e Bound) Bound {
	return Bound{
		...e
		kind: 'wrapped'
		args: [e]
	}
}

fn sum_field(n int, slot &Slot) {
	x := Bound{
		kind: 'k'.repeat(n)
		note: 'o'.repeat(n)
		node: Col{
			name: 'c'.repeat(n)
			slot: slot
		}
	}
	y := wrap(x)
	assert y.kind == 'wrapped'
	assert y.note == 'ooo'
	assert y.args.len == 1
	assert y.args[0].kind == 'kkk'
	assert y.args[0].note == 'ooo'
	assert (y.node as Col).name == 'ccc'
	assert (y.args[0].node as Col).slot.v == 7
	assert x.kind == 'kkk'
	assert (x.node as Col).name == 'ccc'
}

fn main() {
	slot := &Slot{
		v: 7
	}
	eprintln('BEGIN pointer')
	pointer_field(3, slot)
	eprintln('END pointer')
	eprintln('BEGIN option')
	option_field(3)
	eprintln('END option')
	eprintln('BEGIN array')
	array_field(3)
	eprintln('END array')
	eprintln('BEGIN sum')
	sum_field(3, slot)
	eprintln('END sum')
	assert slot.v == 7
	unsafe { free(slot) }
}
"

// The result of `T{...param, f: value}` has its own copy of the other fields, because
// the caller frees both the result and its argument. A pointer field is still shared.
fn test_autofree_copies_the_fields_of_an_updated_parameter() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_update_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_update_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', ...mode,
			...extra_args, '-o', output, 'run', source]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region in ['pointer', 'option', 'array', 'sum'] {
			assert out.output.contains('BEGIN ${region}\n'), out.output
			assert out.output.contains('END ${region}\n'), out.output
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			allocs := trace.count('malloc_noscan ') + trace.count('_v_malloc ') +
				trace.count('vcalloc ')
			assert allocs > 0, '${mode} ${region}: ${out.output}'
			assert trace.count('free ptr:') == allocs, '${mode} ${region}: ${out.output}'
		}
	}
}
