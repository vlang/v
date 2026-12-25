import os

// With -autofree, a sum type value owns the parts of a literal that its constructor wraps, as in
// `Data(Match{ name: p.name })`. A part that is read from other storage must be a copy.
const autofree_sum_cast_literal_parts_source = "import os

struct Match {
	name string
}

struct NoData {}

type Inner = Match | NoData | []string

type Data = Match | NoData | []string | map[string]string | Inner

struct Expr {
	op   string
	data Data
}

struct Predicate {
	name  string
	names []string
}

struct Holder {
mut:
	data Data
	all  []Data
}

struct Maybe {
mut:
	data ?Data
}

fn new_expr(op string, data Data) Expr {
	return Expr{
		op:   op
		data: data
	}
}

fn size(data Data) int {
	return match data {
		Match { data.name.len }
		NoData { 0 }
		[]string { data[0].len }
		map[string]string { data['k'].len }
		Inner { inner_size(data) }
	}
}

fn inner_size(inner Inner) int {
	return match inner {
		Match { inner.name.len }
		NoData { 0 }
		[]string { inner[0].len }
	}
}

fn (p Predicate) compile() Expr {
	data := Data(Match{
		name: p.name
	})
	return new_expr('M', data)
}

fn (p Predicate) literal() Expr {
	return Expr{
		op:   'L'
		data: Data(Match{
			name: p.names[0]
		})
	}
}

fn locals(p Predicate) int {
	mut total := 0
	mut data := Data(NoData{})
	data = Data(Match{p.name})
	total += size(data)
	other := if p.names.len > 0 { Data(Match{p.name}) } else { Data(NoData{}) }
	total += size(other)
	list := Data([p.name])
	total += size(list)
	table := Data({
		'k': p.name
	})
	total += size(table)
	return total
}

fn containers(p Predicate) int {
	mut holder := Holder{
		data: Data(NoData{})
	}
	holder.data = Data(Match{p.name})
	holder.all << Data(Match{p.name})
	all := [Data(Match{p.name}), Data([p.names[0]])]
	return size(holder.data) + size(holder.all[0]) + size(all[0]) + size(all[1])
}

fn owned_parts(p Predicate) int {
	// The sum takes over the string of the local.
	name := p.name + 'x'
	data := Data(Match{
		name: name
	})
	mut total := size(data)
	for item in p.names {
		each := Data(Match{
			name: item
		})
		total += size(each)
	}
	return total
}

// Each literal below is wrapped twice, and takes over the string of a local that is used
// afterwards.
fn nested_declaration(n int) int {
	name := 'd'.repeat(n)
	data := Data(Inner(Match{name}))
	list_name := 'l'.repeat(n)
	list := Data(Inner([list_name]))
	return size(data) + size(list) + name.len + list_name.len
}

fn nested_assignment(n int) int {
	name := 'a'.repeat(n)
	mut data := Data(NoData{})
	data = Data(Inner(Match{name}))
	return size(data) + name.len
}

fn nested_field(n int) int {
	name := 'f'.repeat(n)
	mut holder := Holder{
		data: Data(NoData{})
	}
	holder.data = Data(Inner(Match{name}))
	init_name := 'i'.repeat(n)
	other := Holder{
		data: Data(Inner(Match{init_name}))
	}
	return size(holder.data) + size(other.data) + name.len + init_name.len
}

fn nested_elements(n int) int {
	name := 'e'.repeat(n)
	mut all := [Data(NoData{})]
	all[0] = Data(Inner(Match{name}))
	appended := 'p'.repeat(n)
	all << Data(Inner(Match{appended}))
	literal := 't'.repeat(n)
	list := [Data(Inner(Match{literal}))]
	return size(all[0]) + size(all[1]) + size(list[0]) + name.len + appended.len + literal.len
}

fn nested_map_value(n int) int {
	name := 'v'.repeat(n)
	mut table := map[string]Data{}
	table['a'] = Data(Inner(Match{name}))
	return size(table['a'] or { Data(NoData{}) }) + name.len
}

fn nested_branch(n int) int {
	name := 'b'.repeat(n)
	data := if n > 1 { Data(Inner(Match{name})) } else { Data(NoData{}) }
	return size(data) + name.len
}

struct Store[T] {
mut:
	items []T
}

fn (mut store Store[T]) add(item T) {
	store.items << item
}

// A generic callee stores its argument without a copy.
fn call_argument(n int) int {
	name := 'h'.repeat(n)
	nested_name := 'j'.repeat(n)
	inserted := 'k'.repeat(n)
	mut store := Store[Data]{}
	store.add(Data(Match{name}))
	store.add(Data(Inner(Match{nested_name})))
	store.items.insert(0, Data(Match{inserted}))
	return size(store.items[0]) + size(store.items[1]) + size(store.items[2]) + name.len +
		nested_name.len + inserted.len
}

fn nested_return(n int) Data {
	name := 'r'.repeat(n)
	return Data(Inner(Match{name}))
}

// The caller still owns the field that is read.
fn (p Predicate) nested_borrowed() Data {
	return Data(Inner(Match{p.name}))
}

fn if_return(n int) Data {
	name := 'c'.repeat(n)
	return Data(if n > 1 { Match{name} } else { Match{'c'} })
}

fn match_return(n int) Data {
	name := 'm'.repeat(n)
	return Data(match n {
		0 { Match{'m'} }
		else { Match{name} }
	})
}

fn nested_if_return(n int) Data {
	name := 'g'.repeat(n)
	return Data(Inner(if n > 1 { Match{name} } else { Match{'g'} }))
}

fn maybe_size(maybe ?Data) int {
	if data := maybe {
		return size(data)
	}
	return 0
}

// An option target takes over the parts of the sum too.
fn option_field(n int) int {
	name := 'o'.repeat(n)
	mut maybe := Maybe{}
	maybe.data = Data(Match{name})
	list_name := 'q'.repeat(n)
	mut list := Maybe{}
	list.data = Data([list_name])
	return maybe_size(maybe.data) + maybe_size(list.data) + name.len + list_name.len
}

fn option_nested_field(n int) int {
	name := 's'.repeat(n)
	mut maybe := Maybe{}
	maybe.data = Data(Inner(Match{name}))
	return maybe_size(maybe.data) + name.len
}

fn (mut maybe Maybe) set(name string) {
	maybe.data = Data(Match{name})
}

fn option_method(n int) int {
	name := 'u'.repeat(n)
	mut maybe := Maybe{}
	maybe.set(name)
	return maybe_size(maybe.data) + name.len
}

fn option_map_value(n int) int {
	name := 'w'.repeat(n)
	mut table := map[string]?Data{}
	table['a'] = Data(Match{name})
	return table.len + name.len
}

fn option_element(n int) int {
	name := 'y'.repeat(n)
	mut all := []?Data{len: 1}
	all[0] = Data(Match{name})
	appended := 'z'.repeat(n)
	all << Data(Match{appended})
	return maybe_size(all[0]) + maybe_size(all[1]) + name.len + appended.len
}

// The caller still owns the field that is read.
fn option_borrowed(p Predicate) int {
	mut maybe := Maybe{}
	maybe.data = Data(Match{p.name})
	return maybe_size(maybe.data) + p.name.len
}

// Each literal is stored through the mutable loop variable.
fn loop_storage(n int) int {
	name := 'aa'.repeat(n)
	mut all := [Data(NoData{}), Data(NoData{})]
	for mut item in all {
		item = Data(Match{name})
	}
	mut maybes := [Maybe{}, Maybe{}]
	for mut maybe in maybes {
		maybe.data = Data(Match{name})
	}
	mut table := {
		'a': Data(NoData{})
	}
	for _, mut value in table {
		value = Data(Match{name})
	}
	return size(all[0]) + size(all[1]) + maybe_size(maybes[1].data) +
		size(table['a'] or { Data(NoData{}) }) + name.len
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len + 1
	mut total := 0
	eprintln('BEGIN results')
	for _ in 0 .. 3 {
		p := Predicate{'n'.repeat(n), ['m'.repeat(n + 1)]}
		compiled := p.compile()
		literal := p.literal()
		total += size(compiled.data) + size(literal.data)
		assert p.name == 'nn' && p.names[0] == 'mmm'
	}
	eprintln('END results')
	eprintln('BEGIN values')
	for _ in 0 .. 3 {
		p := Predicate{'n'.repeat(n), ['m'.repeat(n + 1)]}
		total += locals(p) + containers(p) + owned_parts(p)
		assert p.name == 'nn' && p.names[0] == 'mmm'
	}
	eprintln('END values')
	assert total == 84
	total = 0
	for name in ['declaration', 'assignment', 'field', 'elements', 'map_value', 'branch',
		'call_argument', 'return', 'borrowed', 'if_return', 'match_return', 'nested_if_return'] {
		eprintln('BEGIN ' + name)
		for _ in 0 .. 3 {
			total += match name {
				'declaration' { nested_declaration(n) }
				'assignment' { nested_assignment(n) }
				'field' { nested_field(n) }
				'elements' { nested_elements(n) }
				'map_value' { nested_map_value(n) }
				'branch' { nested_branch(n) }
				'call_argument' { call_argument(n) }
				'return' { size(nested_return(n)) }
				'if_return' { size(if_return(n)) }
				'match_return' { size(match_return(n)) }
				'nested_if_return' { size(nested_if_return(n)) }
				else { 0 }
			}
			if name == 'borrowed' {
				p := Predicate{'n'.repeat(n), []}
				data := p.nested_borrowed()
				total += size(data)
				assert p.name == 'nn'
			}
		}
		eprintln('END ' + name)
	}
	assert total == 186
	total = 0
	eprintln('BEGIN options')
	for _ in 0 .. 3 {
		p := Predicate{'n'.repeat(n), []}
		total += option_field(n) + option_nested_field(n) + option_method(n)
		total += option_map_value(n) + option_element(n) + option_borrowed(p)
		assert p.name == 'nn'
	}
	eprintln('END options')
	assert total == 93
	total = 0
	eprintln('BEGIN loop_storage')
	for _ in 0 .. 3 {
		total += loop_storage(n)
	}
	eprintln('END loop_storage')
	assert total == 60
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn count_memory(output string, name string) (int, int) {
	r := region(output, name)
	allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
	return allocs, r.count('free ptr:')
}

fn test_autofree_sum_cast_literal_parts() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_literal_parts_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_literal_parts_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['results', 'values', 'declaration', 'assignment', 'field', 'elements', 'map_value',
			'branch', 'call_argument'] {
			allocs, frees := count_memory(out.output, name)
			assert allocs > 0, out.output
			assert frees == allocs, '${jobs} ${name}: ${out.output}'
		}
		// The caller does not free these results yet, but nothing may be freed twice.
		for name in ['return', 'borrowed', 'if_return', 'match_return', 'nested_if_return', 'options',
			'loop_storage'] {
			allocs, frees := count_memory(out.output, name)
			assert allocs > 0, out.output
			assert frees <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
