module verify

import os

// Nested structs, fixed array and string fields, literal defaults and
// value-neutral struct attributes are part of the record model.

const record_source = '@[heap]
struct Point {
mut:
	x int
	y int = 3
}

@[params]
struct Line {
mut:
	a     Point
	b     Point
	name  string
	steps [4]u8
	tag   int @[required]
}

fn length(l Line) int { return l.b.x - l.a.x }
fn make(n int) Line {
	mut l := Line{}
	l.a = Point{ x: n }
	assert l.a.y == 3
	assert l.steps[2] == 0
	assert l.name.len == 0
	return l
}
fn step(l Line, i int) u8 { return l.steps[i] }
fn named(n string) Line {
	mut l := Line{ name: n }
	assert l.name.len == n.len
	l.name = "ab"
	assert l.name.len == 2
	return l
}
fn branch(flag bool, l Line) Line {
	mut r := l
	if flag { r.name = "x" } else { r.b = Point{ x: 1 } }
	assert flag || r.b.x == 1
	return r
}
'

fn record_program() !Program {
	return generate_partial('records.v', record_source, 64)!
}

fn test_nested_array_and_string_fields_are_modeled() ! {
	program := record_program()!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 5
	assert program.obligations.any(it.function_name == 'length' && it.description.contains('subtraction'))
	assert program.obligations.any(it.function_name == 'step' && it.description.contains('in bounds'))
}

fn test_record_facts_are_proved_and_refuted_by_the_solver() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping record solver checks with ${kind}')
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	program := record_program()!
	for obligation in program.obligations {
		expected := if obligation.function_name in ['length', 'step'] {
			Status.disproved
		} else {
			Status.proved
		}
		assert check(obligation, config)!.status == expected, '${obligation.function_name}: ${obligation.description}'
	}
}

fn test_fields_of_unmodeled_struct_shapes_are_unknown() ! {
	program := generate_partial('shapes.v', 'union Bits {
	i int
	u u32
}
struct Embedding {
	Base
	x int
}
struct Base { y int }
struct Computed { x int = compute() }
fn compute() int { return 1 }
fn bits(b Bits) int { return b.i }
fn embedded(e Embedding) int { return e.y }
fn computed() int {
	c := Computed{}
	assert c.x == 0
	return c.x
}
', 64)!
	// Reading a declared scalar field of an unmodeled struct gives a fresh
	// value, also a field promoted from an embedded struct or of a union.
	assert program.skipped.all(it.function_name != 'bits')
	assert program.skipped.all(it.function_name != 'embedded')
	// A literal with a computed default runs it as unseen code; the field it
	// computes is not assumed to keep its zero value.
	assert program.skipped.all(it.function_name != 'computed'), program.skipped.str()
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for goal in program.obligations.filter(it.function_name == 'computed'
		&& it.description.starts_with('assertion')) {
		assert check(goal, config)!.status != .proved
	}
}

fn test_float_fields_preserve_precision_and_safety() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	source := 'struct Reading {
mut:
	small f32
	wide f64 = -0.25
	scale f32 = 0.1
}
struct Box {
mut:
	r Reading
}
fn defaults() {
	r := Reading{}
	assert r.small == f32(0)
	assert r.wide == -0.25
	assert r.scale == f32(0.1)
}
fn writes(flag bool) {
	mut b := Box{}
	old_box := b
	b.r.wide += 0.5
	assert b.r.wide == 0.25
	assert old_box.r.wide == -0.25
	mut r := b.r
	if flag { r.small = 0.5 } else { r.small = 0.75 }
	assert !flag || r.small == f32(0.5)
	assert flag || r.small == f32(0.75)
	next := Reading{...r, wide: 1.5}
	assert next.small == r.small
	assert next.wide == 1.5
}
fn search() {
	a := [f32(0.1), -0.1, 0.1]
	r := Reading{wide: 0.1}
	assert r.wide !in a
	assert a.index(r.wide) == -1
	assert a.index((r.wide)) == 0
	assert a.last_index(-r.wide) == 1
	assert a.contains(r.wide + 0.0)
	assert a.index(f64(r.wide)) == -1
	assert r.scale in a
}
fn symbolic(a []f32, r Reading) {
	x := r.wide
	assert (r.wide in a) == a.contains(x)
	assert a.last_index(r.wide) == a.last_index(x)
}
fn precision() {
	r := Reading{small: 0.1, wide: 0.1}
	assert f64(r.small) == r.wide
}
fn nan(r Reading) {
	assert r.wide == r.wide
}
fn divide(r Reading) f32 {
	return f32(1) / r.small
}
fn negative_zero() {
	r := Reading{wide: -0.0}
	_ = 1.0 / r.wide
}'
	for bits in [32, 64] {
		program := generate_partial('float_fields.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 20
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				if goal.function_name in ['divide', 'negative_zero'] {
					assert goal.description.starts_with('floating-point divisor is nonzero:')
				} else {
					assert goal.description.starts_with('assertion:')
				}
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['divide', 'nan', 'negative_zero', 'precision']
	}
}

fn test_struct_equality_uses_all_fields_and_preserves_overloads() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	source := 'struct Point {
	x int
	y int = 3
}
type Pixel = Point
struct Label {
mut:
	text string
}
struct Card {
	pos Point
	data [2]u8
mut:
	label Label
}
struct Reading {
	value f32
	samples [2]f64
}
struct Key {
	id int
	tag int
}
fn (a Key) == (b Key) bool { return a.id == b.id }
struct Wrapped {
	key Key
}
struct Payload {
	id int
	data []int
}
fn compare(a Pixel, b Pixel) {
	assert (a == b) == (a.x == b.x && a.y == b.y)
	assert (a != b) == (a.x != b.x || a.y != b.y)
	assert Pixel{x: 1} == Pixel{1, 3}
}
fn same(a Card, b Card) {
	assert a == a
	if a == b {
		assert a.pos == b.pos
		assert a.label.text == b.label.text
		assert a.data[1] == b.data[1]
	}
}
fn change(flag bool) {
	mut a := Card{label: Label{"a"}}
	old := a
	if flag { a.label.text += "b" }
	assert !flag || a == Card{label: Label{"ab"}}
	assert (a != old) == flag
}
fn join(x string, y string) {
	if x.len == 1 && y.len == 1 {
		a := Label{x + y}
		assert a == Label{x + y}
	}
}
fn duplicate(p Point) Point
	ensures result == p
{
	return p
}
fn zeros() {
	a := Reading{-0.0, [0.0, 1.0]!}
	b := Reading{0.0, [-0.0, 1.0]!}
	assert a == b
}
fn nan(a Reading) {
	if a.value != a.value { assert a != a }
	if a.samples[1] != a.samples[1] { assert a != a }
}
fn wrong_nan(a Reading) {
	assert a == a
}
fn wrong_array() {
	assert Card{} == Card{data: [u8(0), 1]!}
}
fn wrong_nested() {
	assert Card{} == Card{pos: Point{1, 3}}
}
fn wrong_custom() {
	a := Wrapped{Key{1, 2}}
	b := Wrapped{Key{1, 3}}
	assert a != b
}
fn wrong_opaque(a Payload, b Payload) {
	if a.id == b.id { assert a == b }
}'
	for bits in [32, 64] {
		program := generate_partial('struct_equality.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 18
		for goal in program.obligations {
			expected := if goal.function_name.starts_with('wrong_')
				&& goal.description.starts_with('assertion:') {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_nested_equality_dispatch_and_short_circuit() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	source := 'struct Key {
	id int
	tag int
}
type Code = Key
struct Pair {
	z bool
	a Code
	b Key
}
struct Envelope {
	pair Pair
	seq int
}
fn compare(a Envelope, b Envelope) {
	same_keys := a.pair.a.id == b.pair.a.id && a.pair.b.id == b.pair.b.id
	assert (a == b) == (a.pair.z == b.pair.z && same_keys && a.seq == b.seq)
	assert (a != b) == (a.pair != b.pair || a.seq != b.seq)
}
fn (a Key) == (b Key) bool { return a.id == b.id }
fn (a Code) == (b Code) bool { return a.tag == b.tag }
fn aliases() {
	a := Pair{true, Code{1, 2}, Key{3, 4}}
	b := Pair{true, Code{1, 3}, Key{3, 7}}
	assert a == b
	assert a.a != b.a
	assert a != Pair{...b, z: false}
}
struct Plain {
	id int
	tag int
}
type Label = Plain
fn (a Label) == (b Label) bool { return a.tag == b.tag }
struct Sticker {
	label Label
}
fn alias_only() {
	a := Sticker{Label{1, 2}}
	b := Sticker{Label{3, 2}}
	assert a != b
	assert a.label == b.label
}
struct Guarded {
	z bool
	a Token
}
struct Token {
	id int
}
fn (a Token) == (b Token) bool {
	if b.id == 0 { panic("unreachable") }
	return a.id == b.id
}
fn mismatch() {
	a := Guarded{true, Token{1}}
	b := Guarded{false, Token{0}}
	assert a != b
	assert false
}'
	for bits in [32, 64] {
		program := generate_partial('nested.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 9
		for goal in program.obligations {
			// A comparison in alphabetical order would panic before the
			// mismatch and make the final assertion unreachable.
			expected := if goal.description == 'assertion: assert false' {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${bits}: ${goal.function_name}: ${goal.description}'
		}
		selected := generate_selected([SourceFile{
			file:        'nested.v'
			source:      source
			module_name: 'main'
		}], bits, only: 'compare')!
		assert selected.checked_names == ['Key.==', 'compare'], selected.checked_names.str()
		assert selected.obligations.len == 2
		for goal in selected.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_struct_membership_in_array_literals() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	source := 'struct Point {
	x int
	y int
}
fn plain(a Point, b Point, c Point) {
	assert a in [b, c, a]
	assert (a !in [b, c]) == (a != b && a != c)
	assert Point{1, 2} !in [Point{}, Point{2, 1}]
}
struct Key {
	id int
	tag int
}
type Code = Key
struct Entry {
	key Code
	rev int
}
fn search(a Code, b Code, c Code) {
	assert (a in [b, c]) == (a.id < b.id || a.id < c.id)
	assert (a !in [b, c]) == (a.id >= b.id && a.id >= c.id)
}
fn nested(a Entry, b Entry) {
	assert (a in [b]) == (a.key.id < b.key.id && a.rev == b.rev)
}
fn (a Key) == (b Key) bool { return a.id < b.id }
fn (a Code) == (b Code) bool { return a.tag == b.tag }
struct Token {
	id int
}
fn (a Token) == (b Token) bool {
	if b.id == 0 { panic("unreachable") }
	return a.id == b.id
}
fn short_circuit() {
	a := Token{1}
	assert a in [a, Token{0}]
	assert false
}
struct Sample {
	x f64
}
fn signed_zero() {
	assert Sample{-0.0} in [Sample{0.0}]
}
fn nan(a Sample) {
	assert a in [a]
}
fn hoisted(a Point, n int) bool {
	return a in [a, Point{5 / n, 0}]
}'
	for bits in [32, 64] {
		program := generate_partial('membership.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 12, program.obligations.len.str()
		for goal in program.obligations {
			// A later comparison can be skipped even when its argument
			// is constructed before the first comparison.
			expected := if goal.function_name == 'nan' || goal.description.contains('divisor is nonzero')
				|| goal.description == 'assertion: assert false' {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${bits}: ${goal.function_name}: ${goal.description}'
		}
		for name in ['search', 'nested'] {
			selected := generate_selected([SourceFile{
				file:        'membership.v'
				source:      source
				module_name: 'main'
			}], bits, only: name)!
			assert selected.checked_names == ['Key.==', name], selected.checked_names.str()
			assert selected.obligations.len == if name == 'search' { 2 } else { 1 }
			for goal in selected.obligations {
				assert check(goal, config)!.status == .proved, goal.description
			}
		}
	}
}

fn test_struct_membership_does_not_discard_writes() ! {
	source := 'struct Key {
mut:
	id int
}
fn bump(mut a Key) Key {
	a.id = 2
	return a
}
fn search() {
	mut a := Key{1}
	_ = a in [bump(mut a)]
	assert a.id == 1
}'
	program := generate_partial('membership.v', source, 64)!
	assert program.skipped.len == 1, program.skipped.str()
	assert program.skipped[0].function_name == 'search'
	assert program.skipped[0].reason.contains('effectful elements')
}

fn test_search_named_struct_arrays() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	source := 'struct Point {
mut:
	x int
}
fn search(a Point, b Point, c Point) {
	items := [a, b, a]
	assert a in items
	assert items.contains(b)
	assert items.index(a) == 0
	assert items.last_index(a) == 2
	if c !in items {
		assert c != a && c != b
		assert items.index(c) == -1
	}
}
fn snapshot() {
	mut a := Point{1}
	items := [a, Point{2}]!
	a.x = 3
	assert a !in items
	assert Point{1} in items
	assert items.index(Point{2}) == 1
}
struct Key {
	id int
	tag int
}
type Code = Key
struct Entry {
	key Code
}
fn direction(a Code, b Code) {
	items := [a]
	assert (b in items) == (a.id < b.id)
	assert items.contains(b) == (a.id < b.id)
}
fn nested(a Entry, b Entry) {
	items := [a]
	assert (items.index(b) == 0) == (a.key.id < b.key.id)
}
fn (a Key) == (b Key) bool { return a.id < b.id }
fn (a Code) == (b Code) bool { return a.tag == b.tag }
struct Token {
	id int
}
fn (a Token) == (b Token) bool {
	if a.id == 0 { panic("invalid token") }
	return a.id == b.id
}
fn short_circuit() {
	a := Token{1}
	items := [a, Token{0}, a]
	assert items.index(a) == 0
	assert items.last_index(a) == 2
	assert false
}
struct Divisor {
	n int
}
fn (a Divisor) == (b Divisor) bool { return 9 / a.n == b.n }
fn all_elements() {
	items := [Divisor{1}, Divisor{0}]
	assert Divisor{9} in items
}
struct Reading {
	x f64
}
fn nan(a Reading) {
	items := [a]
	assert a in items
}
fn stale() {
	mut items := [Point{1}]!
	items[0].x = 2
	copy := items
	assert Point{1} in copy
}
fn escaped() {
	items := [Point{1}]
	mut alias := unsafe { items }
	alias[0] = Point{2}
	assert Point{1} in items
}'
	for bits in [32, 64] {
		program := generate_partial('search.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 27, program.obligations.len.str()
		mut divisors := []Status{}
		for goal in program.obligations {
			if goal.description.contains('divisor is nonzero') {
				// Membership still visits the zero divisor after a match.
				if goal.function_name == 'all_elements' {
					divisors << check(goal, config)!.status
				} else {
					assert check(goal, config)!.status == .disproved
				}
				continue
			}
			expected := if goal.description == 'assertion: assert false'
				|| (goal.function_name in ['nan', 'stale', 'escaped']
					&& goal.description.starts_with('assertion:')) {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${bits}: ${goal.function_name}: ${goal.description}'
		}
		assert divisors == [Status.proved, .disproved]
		for name in ['direction', 'nested'] {
			selected := generate_selected([SourceFile{
				file:        'search.v'
				source:      source
				module_name: 'main'
			}], bits, only: name)!
			assert selected.checked_names == ['Key.==', name], selected.checked_names.str()
		}
	}
	overridden := generate_partial('override.v', 'struct Key {
	id int
}
fn (a []Key) index(key Key) int { return 7 }
fn search(a Key) {
	items := [a]
	assert items.index(a) == 0
}', 64)!
	assert overridden.skipped.len == 0, overridden.skipped.str()
	assert overridden.obligations.len == 1
	assert check(overridden.obligations[0], config)!.status == .disproved
}
