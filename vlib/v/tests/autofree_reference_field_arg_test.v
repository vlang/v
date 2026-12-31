import os

// A struct with a reference field is freed after a call that keeps only the reference.
const autofree_reference_field_arg_source = "@[heap]
struct Plan {
	id int
mut:
	last  ?&Plan
	names []string
}

struct Part {
	plan  &Plan
	names []string
	text  string
}

struct Keeper {
mut:
	plan &Plan
}

fn make(p &Plan, n int) !Part {
	if n < 0 {
		return error('negative')
	}
	return Part{
		plan:  p
		names: ['s'.repeat(n)]
		text:  't'.repeat(n)
	}
}

// keep stores only the reference, which the argument does not own.
fn (mut k Keeper) keep(part Part) int {
	k.plan = part.plan
	return part.names.len
}

fn (part Part) number() i64 {
	return part.plan.id
}

fn plan_of(part Part) &Plan {
	return part.plan
}

fn kept(mut k Keeper, p &Plan, n int) !int {
	return k.keep(make(p, n)!)
}

fn number(p &Plan, n int) !i64 {
	return make(p, n)!.number()
}

fn forwarded(p &Plan, n int) !int {
	return plan_of(make(p, n)!).id
}

fn use_kept(mut k Keeper, p &Plan, n int) {
	count := kept(mut k, p, n) or { 0 }
	assert count == 1
}

fn use_number(p &Plan, n int) {
	id := number(p, n) or { 0 }
	assert id == 7
}

fn use_failing(p &Plan, n int) {
	id := number(p, -n) or { 5 }
	assert id == 5
}

fn use_forwarded(p &Plan, n int) {
	id := forwarded(p, n) or { 0 }
	assert id == 7
}

fn main() {
	plan := &Plan{
		id:    7
		names: ['plan'.repeat(2)]
	}
	other := &Plan{
		id: 8
	}
	mut keeper := Keeper{other}
	eprintln('BEGIN kept')
	use_kept(mut keeper, plan, 3)
	eprintln('END kept')
	eprintln('BEGIN number')
	use_number(plan, 3)
	eprintln('END number')
	eprintln('BEGIN failing')
	use_failing(plan, 3)
	eprintln('END failing')
	eprintln('BEGIN forwarded')
	use_forwarded(plan, 3)
	eprintln('END forwarded')
	text := 'x'.repeat(3)
	assert text == 'xxx' && keeper.plan.id == 7 && keeper.plan.names[0] == 'planplan'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_reference_field_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_reference_field_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_reference_field_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['kept', 'number', 'failing', 'forwarded'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
