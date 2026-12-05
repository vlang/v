// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// The caller frees what it passes to a by-value parameter under -autofree, so a callee
// that stores the parameter must keep its own copy.
const code = 'V403-02'

struct Func {
	name string
}

struct Registry {
mut:
	funcs []Func
	last  string
}

fn text(s string) string {
	return s.repeat(2)
}

fn new_func(name string) Func {
	return Func{name}
}

fn keep(mut all []string, s string) {
	all << s
}

fn (mut r Registry) add(f Func) {
	r.funcs << f
}

fn (mut r Registry) set_last(s string) {
	r.last = s
}

fn ident(s string) string {
	return s
}

fn test_loop_variable_returned_in_a_struct() {
	mut funcs := []Func{}
	for name in [text('abs'), text('mod')] {
		funcs << new_func(name)
	}
	assert funcs.map(it.name) == ['absabs', 'modmod']
}

fn test_loop_local_pushed_into_a_mut_param() {
	mut all := []string{}
	for _ in 0 .. 2 {
		feature := code
		keep(mut all, feature)
	}
	assert all == ['V403-02', 'V403-02']
}

fn test_loop_local_stored_by_a_method() {
	mut r := Registry{}
	for name in [text('round'), text('trunc')] {
		r.add(Func{name})
		r.set_last(name)
	}
	assert r.funcs.map(it.name) == ['roundround', 'trunctrunc']
	assert r.last == 'trunctrunc'
}

fn test_local_returned_by_the_callee() {
	mut all := []string{}
	for name in [text('a'), text('b')] {
		all << ident(name)
	}
	assert all == ['aa', 'bb']
}

fn pick(s string) string {
	return s
}

fn pick_option(s string) ?string {
	if s.len > 0 {
		return s
	}
	return none
}

fn pick_result(s string) !string {
	if s.len > 0 {
		return s
	}
	return error('empty')
}

fn picked(s string) string {
	x := text(s)
	a := pick(x)
	b := pick_option(x) or { '' }
	c := pick_result(x) or { '' }
	return a + b + c
}

fn test_param_returned_as_plain_option_and_result() {
	for _ in 0 .. 3 {
		assert picked('ab') == 'abababababab'
	}
}

fn choose(a string, b string, first bool) string {
	if first {
		return a
	}
	return b
}

fn chosen(first bool) string {
	a := text('a')
	b := text('b')
	return choose(a, b, first)
}

// Either parameter can be returned, so each path returns a copy and the caller frees both
// of its locals.
fn test_param_returned_on_one_of_two_paths() {
	for _ in 0 .. 3 {
		assert chosen(true) == 'aa'
		assert chosen(false) == 'bb'
	}
}

// A type with its own free() and no clone() can't be copied, so the callee stores the
// argument as it is. A struct literal argument then takes the locals in its fields, as
// `f := Routine{name: name}` would, and the caller doesn't free them.
struct Routine {
	name string
	size int
}

fn (mut f Routine) free() {}

struct Routines {
mut:
	all []Routine
}

fn (mut r Routines) register(f Routine) {
	r.all << f
}

fn size_of(name string) int {
	return name.len
}

fn test_literal_argument_of_uncopyable_type_takes_its_fields() {
	mut r := Routines{}
	for name in [text('a'), text('b')] {
		r.register(Routine{
			name: name
			size: size_of(name)
		})
	}
	for name in [text('c')] {
		r.register(Routine{
			name: name
		})
	}
	assert r.all.map(it.name) == ['aa', 'bb', 'cc']
	assert r.all.map(it.size) == [2, 2, 0]
}

struct Tagged {
	name string
	tags []string
	id   int
}

fn (mut t Tagged) free() {}

struct TaggedList {
mut:
	all []Tagged
}

fn (mut l TaggedList) add(t Tagged) {
	l.all << t
}

// A positional literal takes its locals too, including the elements of an array literal.
// `Tagged` has its own free() and an int field, so the callee stores it without a copy.
fn add_tagged(mut l TaggedList) {
	for name in [text('a'), text('b')] {
		tag := name.clone()
		l.add(Tagged{name, [tag], 1})
	}
}

fn test_literal_argument_takes_array_literal_elements() {
	mut l := TaggedList{}
	add_tagged(mut l)
	assert l.all.map(it.name) == ['aa', 'bb']
	assert l.all.map(it.tags) == [['aa'], ['bb']]
}

struct Label {
	name string
	note string
}

struct Named {
	a     string
	b     string
	extra ?&Label
}

fn renamed(l Label, b string) Named {
	return Named{
		a: l.name
		b: b
	}
}

fn first_names(l Label) []string {
	return [l.name]
}

// A field of a parameter put in a returned literal is a copy too. The caller frees the
// argument and the result separately.
fn test_parameter_field_in_a_returned_literal() {
	l := Label{text('a'), text('b')}
	for _ in 0 .. 3 {
		n := renamed(l, text('c'))
		assert n.a == 'aa'
		assert first_names(l) == ['aa']
	}
	assert l.name == 'aa'
}

struct Pair {
	a string
	b string
}

struct Labelled {
	pair  Pair
	extra ?&Label
}

fn relabelled(p Pair, b string) Labelled {
	return Labelled{
		pair: Pair{
			...p
			b: b
		}
	}
}

fn spread(p Pair, b string) Pair {
	return Pair{
		...p
		b: b
	}
}

// `T{...param}` copies the other fields of the parameter into the new value.
fn test_parameter_spread_in_a_returned_literal() {
	p := Pair{text('a'), text('b')}
	for _ in 0 .. 3 {
		l := relabelled(p, text('c'))
		assert l.pair.a == 'aa'
		assert l.pair.b == 'cc'
		s := spread(p, text('d'))
		assert s.a == 'aa'
	}
	assert p.a == 'aa'
}

struct Payload {
	s string
}

struct Shared {
	id      int
	payload &Payload
}

// clone shares the payload, which free() leaves alone.
fn (s Shared) clone() Shared {
	return Shared{
		...s
	}
}

fn (mut s Shared) free() {}

// A struct update from the receiver inside the type's own clone() can't copy the
// receiver with that clone().
fn test_parameter_spread_in_its_own_clone() {
	s := Shared{
		id:      1
		payload: &Payload{text('p')}
	}
	for _ in 0 .. 3 {
		c := s.clone()
		assert c.id == 1
		assert c.payload.s == 'pp'
	}
}

struct Captured {
mut:
	s string
}

fn (mut c Captured) free() {
	unsafe { c.s.free() }
}

fn (c Captured) clone() Captured {
	return Captured{
		s: c.s.clone()
	}
}

fn (c Captured) compile() fn () Captured {
	return fn [c] () Captured {
		return c
	}
}

fn captured_names(c Captured) fn () []string {
	return fn [c] () []string {
		return [c.s]
	}
}

// A closure keeps its by-value captures and can run again, so what it returns from them
// is a copy.
fn test_closure_returning_its_capture() {
	c := Captured{
		s: text('c')
	}
	f := c.compile()
	g := captured_names(c)
	for _ in 0 .. 3 {
		r := f()
		assert r.s == 'cc'
		assert g() == ['cc']
	}
	assert c.s == 'cc'
}

struct Col {
	name Label
	def  ?&Label
}

struct Cols {
	cols  []Col
	first Col
}

fn (c Cols) at(i int) !Col {
	if i < c.cols.len {
		return c.cols[i]
	}
	return error('no column')
}

fn (c Cols) first_col() Col {
	return c.first
}

fn col_name(c &Cols) string {
	col := c.at(0) or { return '' }
	first := c.first_col()
	return col.name.name + first.name.name
}

// A field or element of a parameter returned as it is, of a type that the caller drops
// field by field (an option field here), is a copy.
fn test_returned_element_of_a_type_dropped_field_by_field() {
	c := &Cols{
		cols:  [Col{
			name: Label{text('a'), text('b')}
		}]
		first: Col{
			name: Label{text('c'), text('d')}
		}
	}
	for _ in 0 .. 3 {
		assert col_name(c) == 'aacc'
	}
	assert c.cols[0].name.name == 'aa'
	assert c.first.name.name == 'cc'
}

struct Constraint {
	name string
}

struct Renamed {
	name string
}

fn (c Constraint) pushed() []string {
	mut names := []string{}
	names << c.name
	return names
}

fn (c Constraint) pushed_local() []string {
	mut names := []string{}
	name := c.name
	names << name
	return names
}

fn (c Constraint) renamed() Renamed {
	name := c.name
	return Renamed{name}
}

fn (c Constraint) count() int {
	mut used := map[string]bool{}
	for name in c.pushed() {
		used[name] = true
	}
	for name in c.pushed_local() {
		used[name + '!'] = true
	}
	r := c.renamed()
	return used.len + r.name.len
}

// A field of a parameter appended to an array, or put in a variable first, is a copy.
fn test_parameter_field_appended_to_a_returned_array() {
	c := Constraint{text('pk')}
	for _ in 0 .. 3 {
		assert c.count() == 6
		assert text('xy') == 'xyxy'
	}
	assert c.name == 'pkpk'
}

struct Ident {
	name string
}

struct Scope {
	columns []Ident
}

struct Correlation {
	columns []Ident
}

fn correlation_of(scope Scope, corr Correlation) Correlation {
	return Correlation{
		columns: if corr.columns.len > 0 { corr.columns } else { scope.columns }
	}
}

fn correlation_by_kind(scope Scope, corr Correlation, kind int) Correlation {
	return Correlation{
		columns: match kind {
			0 { corr.columns }
			else { scope.columns }
		}
	}
}

// A field of a parameter yielded by an `if` or `match` in a returned literal is a copy.
fn test_parameter_field_in_a_branch_of_a_returned_literal() {
	for kind in 0 .. 2 {
		mut scopes := [Scope{
			columns: [Ident{text('x')}]
		}]
		mut corrs := [Correlation{
			columns: [Ident{text('y')}]
		}]
		empty := Correlation{}
		mut c := correlation_of(scopes[0], if kind == 0 { empty } else { corrs[0] })
		mut m := correlation_by_kind(scopes[0], corrs[0], kind)
		want_c := if kind == 0 { 'xx' } else { 'yy' }
		want_m := if kind == 0 { 'yy' } else { 'xx' }
		assert c.columns[0].name == want_c
		assert m.columns[0].name == want_m
		c = Correlation{}
		m = Correlation{}
		scopes.pop()
		corrs.pop()
		assert c.columns.len + m.columns.len + scopes.len + corrs.len == 0
	}
}

struct SetOp {
	op string
}

struct SetQuery {
	body SetOp
	n    int
}

struct SetOperation {
	op string
}

fn new_set_operation(op SetOp) &SetOperation {
	return &SetOperation{
		op: op.op
	}
}

fn plan_set_operation() &SetOperation {
	mut q := SetQuery{
		body: SetOp{text('UNION')}
	}
	o := new_set_operation(q.body)
	q = SetQuery{
		n: 1
	}
	assert q.n == 1
	return o
}

// A field of a parameter in a returned heap literal (`&T{...}`) is a copy too.
fn test_parameter_field_in_a_returned_heap_literal() {
	for _ in 0 .. 3 {
		o := plan_set_operation()
		assert o.op == 'UNIONUNION'
	}
}

struct AggCall {
	name string
}

struct Literal {
	s string
}

type Term = &AggCall | Literal

struct SubQuery {
	label string
	term  Term
	limit ?int
}

struct WithElement {
	name  string
	query SubQuery
}

type PrimaryBody = SubQuery | int

struct QueryPrimary {
	body PrimaryBody
}

fn query_primary(element WithElement) QueryPrimary {
	return QueryPrimary{
		body: element.query
	}
}

fn element_query(element WithElement) SubQuery {
	return element.query
}

// A parameter field that holds a sum with a pointer variant is copied too, both into a
// returned literal and when it is returned as it is: the copy clones the pointed-to value.
fn test_parameter_field_holding_a_pointer_sum() {
	for _ in 0 .. 3 {
		mut scopes := [][]WithElement{}
		scopes << [
			WithElement{
				name:  text('a')
				query: SubQuery{
					label: text('q')
					term:  Term(&AggCall{text('n')})
				}
			},
		]
		mut p := query_primary(scopes[0][0])
		q := element_query(scopes[0][0])
		scopes.pop()
		if p.body is SubQuery {
			assert p.body.label == 'qq'
		}
		assert q.label == 'qq'
		p = query_primary(WithElement{
			name:  text('b')
			query: SubQuery{
				label: text('r')
				term:  Literal{text('l')}
			}
		})
		assert p.body is SubQuery
	}
}
