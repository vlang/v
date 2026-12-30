import os
import v.tempname

const autofree_sum_variant_clone_source = r"
struct Val {
	value  int
	clones &int
	cloned bool
	large  bool
}

// No allocation is released here: a missing clone must fail an assertion safely.
fn (mut v Val) free() {}

fn (v Val) clone() Val {
	// The counter is shared only to observe clone dispatch.
	unsafe { *v.clones += 1 }
	return Val{
		value:  v.value
		clones: v.clones
		cloned: true
		large:  v.large
	}
}

fn (v Val) literal() string {
	return '${v.value}'
}

struct Gen {}

type Spec = Gen | Val

interface Plan {
	name() string
}

struct Sub {
	plan Plan
}

struct Derived {
	value Val
}

type Data = Derived | Sub | Val | bool

struct Out {
	op   string
	data Data
}

fn (g Gen) compile() !Out {
	return Out{
		data: true
	}
}

// Explicit borrows keep this fixture on the clone path even without heap storage.
fn (e &Val) compile() !Out {
	op := if e.large { '' } else { 'VALUE ${e.literal()}' }
	return Out{
		op:   op
		data: *e
	}
}

fn (s Spec) compile() !Out {
	match s {
		Gen, Val { return s.compile()! }
	}
}

fn (d &Derived) compile() !Out {
	return Out{
		data: *d
	}
}

fn check_custom_clone() {
	mut clones := 0
	s := Spec(Val{
		value:  42
		clones: &clones
	})
	for _ in 0 .. 2 {
		o := s.compile() or { panic(err) }
		assert o.op == 'VALUE 42'
		if o.data is Val {
			assert o.data.value == 42
			assert o.data.cloned
		} else {
			assert false
		}
	}
	assert clones == 2
	if s is Val {
		assert s.value == 42
		assert !s.cloned
	} else {
		assert false
	}
}

fn check_derived_clone() {
	mut clones := 0
	original := Derived{
		value: Val{
			value:  7
			clones: &clones
		}
	}
	for _ in 0 .. 2 {
		o := original.compile() or { panic(err) }
		if o.data is Derived {
			assert o.data.value.value == 7
			assert o.data.value.cloned
		} else {
			assert false
		}
	}
	assert clones == 2
	assert !original.value.cloned
}

fn main() {
	check_custom_clone()
	check_derived_clone()
	g := Spec(Gen{})
	o := g.compile() or { panic(err) }
	if o.data is bool {
		assert o.data
	} else {
		assert false
	}
	println('ok')
}
"

const autofree_sum_uncloneable_source = r"
interface Plan {
	name() string
}

struct PlanImpl {}

fn (p PlanImpl) name() string {
	return 'plan'
}

struct Sub {
	plan Plan
}

type Data = Sub | bool

fn copy_borrowed_sub(value &Sub) Data {
	return *value
}

fn copy_borrowed_data(value &Data) Data {
	return *value
}

fn main() {
	sub := Sub{plan: PlanImpl{}}
	copied_sub := copy_borrowed_sub(&sub)
	_ = copied_sub
	data := Data(Sub{plan: PlanImpl{}})
	copied_data := copy_borrowed_data(&data)
	_ = copied_data
}
"

const sum_clone_modes = [['-no-parallel'], []string{}]

fn run_sum_clone_commands(commands [][]string) []os.Result {
	mut jobs := []thread os.Result{cap: commands.len}
	for command in commands {
		jobs << spawn os.exec(command)
	}
	return jobs.wait()
}

fn test_autofree_clones_promoted_sum_variants() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_clone_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_variant_clone_source)!
	compiler := os.getenv('VTEST_CC')
	compiler_flags := if compiler == '' { []string{} } else { ['-cc', compiler] }
	mut commands := [][]string{}
	for i, mode in sum_clone_modes {
		output := os.join_path(root, 'program_${i}')
		commands << [@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			...compiler_flags, ...mode, '-o', output, 'run', source]
	}
	for i, out in run_sum_clone_commands(commands) {
		mode := sum_clone_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${mode}: ${out.output}'
	}
}

fn test_autofree_rejects_uncloneable_borrowed_sum_copies() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_uncloneable_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_uncloneable_source)!
	mut commands := [][]string{}
	for i, mode in sum_clone_modes {
		output := os.join_path(root, 'program_${i}.c')
		commands << [@VEXE, '-nocache', '-nocolor', '-autofree', '-gc', 'none', ...mode, '-o',
			output, source]
	}
	reason := 'requires ownership destruction but has no compatible `clone()` method'
	for i, out in run_sum_clone_commands(commands) {
		assert out.exit_code != 0, '${commands[i]}: ${out.output}'
		lines := out.output.split_into_lines()
		for typ in ['Sub', 'Data'] {
			expected := 'cannot copy borrowed `${typ}` value'
			assert lines.any(it.contains(expected) && it.contains(reason)), 'missing diagnostic for ${typ} in ${commands[i]}: ${out.output}'
		}
	}
}
