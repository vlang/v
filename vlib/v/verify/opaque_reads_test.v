module verify

import os

// Reads through unmodeled values give fresh values of their declared types,
// and values that become unmodeled let the locals they point to escape.

fn opaque_reads_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping unmodeled read solver checks with ${kind}')
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
}

fn statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

const opaque_read_source = 'struct Node[T] {
	val   T
	count int
	next  &Node[T] = unsafe { nil }
	m     map[string]int
}
struct H {
	buf []u8
	p   voidptr
	n   int
}
struct B {
mut:
	t Inner
	n int
}
struct Inner {
mut:
	start i64
}
fn (mut i Inner) reset() {
	i.start = 0
	for {}
}
fn nonneg(h H) {
	assert h.buf.len >= 0
}
fn positive(h H) {
	assert h.buf.len > 0
}
fn same_count(h Node[int]) {
	x := h.count
	assert x == h.count
}
fn count_after_call(h Node[int]) {
	x := h.count
	touch(h)
	assert x == h.count
}
fn touch(h Node[int]) {
	for {}
}
fn null(h H) int {
	if h.p == unsafe { nil } {
		return 0
	}
	return 1
}
fn member(h Node[int], k string) bool {
	return k in h.m
}
fn field_receiver() {
	mut b := B{}
	b.n = 2
	b.t.reset()
	assert b.n == 2
}
fn field_receiver_changes() {
	mut b := B{}
	b.t.reset()
	assert b.t.start == 5
}
fn count_bytes(s string) int {
	if s.len > 3 {
		return 0
	}
	mut n := 0
	for c in s {
		if c == `a` {
			n++
		}
	}
	assert n <= s.len
	return n
}
fn label(n int, s string) ?string {
	if n < 0 {
		return none
	}
	return s + s
}
'

fn test_reads_through_unmodeled_values_are_fresh() ! {
	program := generate_partial('opaque_reads.v', opaque_read_source, 64)!
	for skipped in program.skipped {
		assert skipped.function_name in ['Inner.reset', 'touch'], skipped.str()
	}
	config := opaque_reads_config() or { return }
	assert statuses(program, 'nonneg', config)! == [Status.proved]
	assert statuses(program, 'positive', config)! == [Status.disproved]
	// Two reads of one unmodeled field without a write in between agree.
	assert statuses(program, 'same_count', config)! == [Status.proved]
	assert statuses(program, 'count_after_call', config)! == [Status.disproved]
	assert statuses(program, 'field_receiver', config)! == [Status.proved]
	assert statuses(program, 'field_receiver_changes', config)! == [Status.disproved]
	assert statuses(program, 'count_bytes', config)!.all(it == .proved)
}

const escaping_cases = {
	'array stored in an unmodeled field':   'fn C.vaudit_zero(p voidptr)
struct H {
	buf []u8
	n   int
}
fn t() {
	a := [u8(1), 2]
	h := H{ buf: a }
	C.vaudit_zero(h)
	assert a[0] == 1
}
'
	'array stored and written by a callee': 'fn C.zap_arr(a []u8)
struct H {
	buf []u8
	n   int
}
fn poke(h H) {
	C.zap_arr(h.buf)
}
fn t() {
	a := [u8(1), 2]
	h := H{ buf: a }
	poke(h)
	assert a[0] == 1
}
'
	'address cast to voidptr':              'fn C.vaudit_zero(p voidptr)
fn t() {
	mut x := 1
	p := voidptr(&x)
	x = 5
	C.vaudit_zero(&u8(p))
	assert x == 5
}
'
	'element address cast to a pointer':    'fn C.vaudit_zero(p voidptr)
fn t() {
	a := [1, 2]
	p := &u8(&a[0])
	C.vaudit_zero(p)
	assert a[0] == 1
}
'
	'array appended to an array of arrays': 'fn C.zap_arrs(a [][]int)
fn t() {
	a := [1, 2]
	mut list := [][]int{}
	list << a
	C.zap_arrs(list)
	assert a[0] == 1
}
'
}

fn test_values_that_become_unmodeled_escape() ! {
	config := opaque_reads_config() or { return }
	for label, source in escaping_cases {
		program := generate_partial('escapes.c.v', source, 64)!
		if program.skipped.any(it.function_name == 't') { continue }
		results := statuses(program, 't', config)!
		assert results.len > 0, label
		assert !results.contains(.proved), label
	}
}

// Programs from a soundness audit. Every assertion fails at run time.
const audit_cases = {
	'pointer kept by C, written by a later call': 'fn C.keep(p voidptr)
fn C.poke()
fn check() {
	mut x := 0
	C.keep(voidptr(&x))
	x = 0
	C.poke()
	assert x == 0
}
'
	'kept pointer written by a field method':     'fn C.keep(p voidptr)
fn C.poke()
struct Timer {
mut:
	ticks int
}
struct Box {
mut:
	timer Timer
	k     int
}
fn (mut t Timer) stop() {
	C.poke()
	t.ticks = 0
}
fn check() {
	mut b := Box{}
	C.keep(voidptr(&b.k))
	b.k = 0
	b.timer.stop()
	assert b.k == 0
}
'
	'pointer stored by a checked method':         'struct Timer {
mut:
	owner voidptr
}
struct Box {
mut:
	timer Timer
	k     int
}
fn (mut b Box) init() {
	b.timer = Timer{
		owner: voidptr(&b.k)
	}
}
fn (mut t Timer) stop() {
	unsafe {
		mut p := &int(t.owner)
		*p = 9
	}
}
fn check() {
	mut b := Box{}
	b.init()
	b.k = 0
	b.timer.stop()
	assert b.k == 0
}
'
	'mut argument escaping in a checked callee':  'fn C.keep(p voidptr)
fn C.poke_p(q voidptr)
struct Foo {
mut:
	n int
}
fn reg(mut q Foo) {
	C.keep(voidptr(&q.n))
}
fn check() {
	mut x := Foo{}
	reg(mut x)
	x.n = 0
	h := voidptr(0)
	C.poke_p(h)
	assert x.n == 0
}
'
	'array stored by a checked callee':           'struct S {
mut:
	items []int
	n     int
}
fn wrap(a []int) S {
	return S{
		items: a
	}
}
fn poke(items []int) {
	mut h := S{
		items: items
	}
	h.items[0] = 9
}
fn check() {
	a := [3, 2, 1]
	s := wrap(a)
	poke(s.items)
	assert a[0] == 3
}
'
	'map stored in an unmodeled field':           'struct S {
mut:
	m map[string]int
}
fn put(m map[string]int) {
	mut h := S{
		m: m
	}
	h.m["a"] = 9
}
fn check() {
	m := {
		"a": 1
	}
	s := S{
		m: m
	}
	put(s.m)
	assert m["a"] == 1
}
'
	'string result sharing a mutable array':      'fn C.view(b []u8) string
fn check() {
	mut buf := [u8(97), 98, 99]
	s := C.view(buf)
	if s.len != 3 {
		return
	}
	first := s[1]
	buf[1] = first + 1
	assert s[1] == first
}
'
	'string result of a checked view':            'fn C.tos(p &u8, n int) string
fn view(b []u8) string {
	return C.tos(&b[0], b.len)
}
fn check() {
	mut buf := [u8(97), 98, 99]
	s := view(buf)
	if s.len != 3 {
		return
	}
	first := s[1]
	buf[1] = first + 1
	assert s[1] == first
}
'
	'generic field named like an alias':          'type T = u8
struct Box[T] {
	x T
}
fn check(p &Box[i64]) {
	v := p.x
	assert v <= 255
}
'
	'array result sharing an unmodeled field':    'struct S {
mut:
	items []int
}
fn (s S) view() []int {
	return s.items
}
fn poke(items []int) {
	mut h := S{
		items: items
	}
	h.items[0] = 9
}
fn check(s S) {
	v := s.view()
	if v.len == 0 {
		return
	}
	x := v[0]
	poke(s.items)
	assert v[0] == x
}
'
}

fn test_audited_programs_are_never_proved() ! {
	config := opaque_reads_config() or { return }
	for label, source in audit_cases {
		program := generate_partial('audit.c.v', source, 64)!
		for goal in program.obligations.filter(it.description.starts_with('assertion')) {
			assert check(goal, config)!.status != .proved, '${label}: ${goal.description}'
		}
	}
}

fn test_generic_arguments_from_other_modules_keep_the_struct_module() ! {
	config := opaque_reads_config() or { return }
	program := generate_sources([
		SourceFile{
			file:          'beta/beta.v'
			module_name:   'beta'
			is_dependency: true
			source:        'module beta
pub struct Foo {
pub:
	y int
}
'
		},
		SourceFile{
			file:        'alpha/alpha.v'
			module_name: 'alpha'
			imports:     {
				'beta': 'beta'
			}
			source:      'module alpha
import beta
pub struct Box[T] {
pub:
	x i64
	t T
}
pub fn get(p &Box[beta.Foo]) {
	v := p.x
	assert v <= 255
}
'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'alpha': 'alpha'
			}
			source:      'import alpha
struct Box {
	x u8
}
fn run() {
	_ := Box{}
}
'
		},
	], 64)!
	for goal in program.obligations.filter(it.description.starts_with('assertion')) {
		assert check(goal, config)!.status != .proved, goal.description
	}
}

const snapshot_source = 'fn C.zap(p voidptr)
struct B {
mut:
	buf []u8
	pos int
}
fn next(b B) u8 {
	if b.pos >= 0 && b.pos < b.buf.len {
		return b.buf[b.pos]
	}
	return 0
}
fn guarded(b B) {
	if b.buf.len < 1 {
		return
	}
	assert b.buf[0] == b.buf[0]
}
fn after_call(b B) {
	if b.buf.len < 1 {
		return
	}
	x := b.buf[0]
	C.zap(voidptr(&b))
	assert b.buf[0] == x
}
fn through_reference(b B, p &u8) {
	if b.buf.len < 1 {
		return
	}
	x := b.buf[0]
	unsafe {
		*p = x + 1
	}
	assert b.buf[0] == x
}
'

fn test_unmodeled_arrays_are_snapshots_between_writes() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('snapshots.c.v', snapshot_source, 64)!
	for name in ['next', 'guarded'] {
		assert program.obligations.filter(it.function_name == name).all(check(it, config)!.status == .proved), name
	}
	for name in ['after_call', 'through_reference'] {
		for goal in program.obligations.filter(it.function_name == name
			&& it.description.starts_with('assertion')) {
			assert check(goal, config)!.status != .proved, name
		}
	}
}

const method_source = '@[flag]
enum Perm {
	read
	write
	exec
}
enum Kind {
	word
	space
}
fn (k Kind) is_word() bool {
	return k == .word
}
interface Source {
mut:
	next() int
}
fn flags(p Perm) {
	if p.has(.read) {
		assert p.has(.read | .write)
	}
	both := Perm.read | Perm.exec
	assert both.all(.read | .exec)
	assert !both.has(.write)
}
fn any_flag(p Perm) {
	assert p.has(.read)
}
fn words(k Kind) bool {
	return k.is_word()
}
fn pull(mut s Source) int {
	return s.next()
}
fn option(args []string) bool {
	if args.len < 1 {
		return false
	}
	a := args[0]
	if a.len > 1 && a[0] == `-` {
		return a[1] == `-`
	}
	return false
}
'

fn test_methods_of_enums_interfaces_and_string_elements() ! {
	program := generate_partial('methods.v', method_source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	config := opaque_reads_config() or { return }
	assert statuses(program, 'flags', config)!.all(it == .proved)
	assert statuses(program, 'any_flag', config)! == [Status.disproved]
	assert program.obligations.filter(it.function_name == 'option').all(check(it, config)!.status == .proved)
}

// Programs from a soundness audit of snapshots. Each `check` has an
// assertion that fails at run time; with loops, one of its copies must fail.
const snapshot_audit_cases = {
	'inlined method reading the same path':    'struct B {
mut:
	buf []u8
	pos int
}
fn (b B) same(n int) bool {
	return b.buf.len == n
}
fn check(b B, c B) {
	assert c.same(b.buf.len)
}
'
	'contract reading the same path':          'struct B {
mut:
	buf []u8
	pos int
}
fn same(n int, b B) bool
	ensures result == (b.buf.len == n)
{
	return b.buf.len == n
}
fn check(b B, c B) {
	assert same(b.buf.len, c)
}
'
	'guard of an invariant loop':              'fn C.poke_global()
struct B {
mut:
	buf []u8
	pos int
}
fn check(b B) {
	if b.buf.len < 1 || b.buf[0] != 5 {
		return
	}
	for b.buf[0] == 5 {
		assert true, "invariant"
		C.poke_global()
	}
	assert false
}
'
	'assignment to the target of a reference': 'struct B {
mut:
	buf []u8
	pos int
}
fn check(b0 B, c B) {
	mut b := b0
	r := &b
	{
		if r.buf.len != 1 {
			return
		}
		b = c
		assert r.buf.len == 1
	}
}
'
	'assignment at the top of a body':         'struct B {
mut:
	buf []u8
	pos int
}
fn check(b0 B, c B) {
	mut b := b0
	if b.buf.len != 1 {
		return
	}
	b = c
	assert b.buf.len == 1
}
'
	'loop variable of a for-in loop':          'struct B {
mut:
	buf []u8
	pos int
}
fn check(bs []B) {
	if bs.len > 2 {
		return
	}
	mut was_empty := false
	for i, x in bs {
		if i == 0 {
			if x.buf.len == 0 {
				was_empty = true
			}
		} else {
			assert (x.buf.len == 0) == was_empty
		}
	}
}
'
	'loop over a field that the body grows':   'struct S {
mut:
	items []int
}
fn grow(mut s S) {
	s.items << 9
}
fn check(mut s S) {
	if s.items.len != 1 {
		return
	}
	mut n := 0
	for _ in s.items {
		grow(mut s)
		n++
		if n > 2 {
			break
		}
	}
	assert n < 2
}
'
	'loop over a field whose element changes': 'struct S {
mut:
	items []int
}
fn set(mut s S) {
	s.items[1] = 7
}
fn check(mut s S) {
	if s.items.len != 2 || s.items[1] != 2 {
		return
	}
	for i, x in s.items {
		if i == 0 {
			set(mut s)
		} else {
			assert x == 2
		}
	}
}
'
	'length of a field after a writing loop':  'struct S {
mut:
	items []int
}
fn grow(mut s S) {
	s.items << 9
}
fn check(mut s S) {
	n := s.items.len
	for _ in s.items {
		grow(mut s)
		break
	}
	assert s.items.len == n
}
'
}

// Loops over fields whose bodies write are checked, not skipped.
fn test_loops_over_fields_that_the_body_writes() ! {
	config := opaque_reads_config() or { return }
	for label in ['loop over a field that the body grows', 'loop over a field whose element changes',
		'length of a field after a writing loop'] {
		program := generate_partial('field_loop.c.v', snapshot_audit_cases[label], 64)!
		assert !program.skipped.any(it.function_name == 'check'), label
		results := statuses(program, 'check', config)!
		assert results.len > 0, label
		assert !results.all(it == .proved), label
	}
}

fn test_snapshots_never_outlive_a_write() ! {
	config := opaque_reads_config() or { return }
	for label, source in snapshot_audit_cases {
		program := generate_partial('snapshot_audit.c.v', source, 64)!
		if program.skipped.any(it.function_name == 'check') { continue }
		results := statuses(program, 'check', config)!
		assert results.len > 0, label
		assert !results.all(it == .proved), label
	}
}

const element_source = 'struct Node {
	left  int
	right int
}
struct Tree {
	nodes  []Node
	keys   []string
	succ   map[int][]int
	counts map[string]int
	mode   Mode
}
enum Mode {
	fast
	safe
}
struct Box[T] {
	v T
	n int = 3
}
struct Lazy {
	x int = compute()
}
fn compute() int {
	return 1
}
fn left_of(t Tree, idx int) int {
	if idx < 0 || idx >= t.nodes.len {
		return -1
	}
	return t.nodes[idx].left
}
fn moved_index(t Tree, i int, j int) {
	if i < 0 || i >= t.nodes.len || j < 0 || j >= t.nodes.len {
		return
	}
	mut k := i
	x := t.nodes[k].left
	k = j
	assert t.nodes[k].left == x
}
fn successors(t Tree, from int) int {
	o := t.succ[from]
	return o.len
}
fn count(t Tree, k string) int {
	c := t.counts[k] or { return 0 }
	return c
}
fn is_safe(t Tree) bool {
	return t.mode == .safe
}
fn boxed(x int) Box[int] {
	return Box[int]{
		v: x
	}
}
fn lazy() Lazy {
	return Lazy{}
}
fn longest(t Tree) int {
	if t.keys.len > 3 {
		return 0
	}
	mut m := 0
	for key in t.keys {
		if key.len > m {
			m = key.len
		}
	}
	assert m >= 0
	return m
}
'

fn test_elements_maps_literals_and_loops_of_unmodeled_values() ! {
	program := generate_partial('elements.v', element_source, 64)!
	for skipped in program.skipped {
		assert skipped.function_name == 'compute', skipped.str()
	}
	// A literal whose defaults run code runs it as unseen code.
	assert program.skipped.all(it.function_name != 'lazy')
	config := opaque_reads_config() or { return }
	assert program.obligations.filter(it.function_name == 'left_of').all(check(it, config)!.status == .proved)
	assert statuses(program, 'moved_index', config)! == [Status.disproved]
	assert statuses(program, 'longest', config)!.all(it == .proved)
}

// Programs from a soundness audit of code that runs implicitly. The listed
// assertion lines fail at run time, so some copy of each must not be proved.
const implicit_code_cases = [
	ImplicitCase{
		label:  'str method writing during a for-in snapshot'
		lines:  [20]
		source: "struct S {
	items []int
	n     int
}

fn (s S) str() string {
	unsafe {
		s.items[1] = 99
	}
	return 's'
}

fn check(s S) {
	if s.items.len != 2 || s.items[1] != 5 {
		return
	}
	for i, x in s.items {
		t := '\${s}'
		if i == 1 {
			assert x == 5
		}
	}
}

"
	},
	ImplicitCase{
		label:  'missing map key building struct defaults'
		lines:  [30]
		source: "struct Cell {
mut:
	v int
}

const the_cell = &Cell{
	v: 1
}

fn compute() int {
	unsafe {
		mut p := &int(voidptr(the_cell))
		*p += 6
	}
	return 3
}

struct Inner {
	x int = compute()
}

struct R {
	m map[string]Inner
	c &Cell
}

fn check(r R) {
	a := r.c.v
	v := r.m['zz']
	assert r.c.v == a
}

fn check_or(r R) {
	a := r.c.v
	v := r.m['zz'] or { return }
	assert r.c.v == a
}

"
	},
	ImplicitCase{
		label:  'operator overloads writing memory'
		lines:  [30, 42]
		source: 'struct Cell {
mut:
	v int
}

struct Node {
	c &Cell
	k int
}

fn (a Node) < (b Node) bool {
	unsafe {
		mut p := &int(voidptr(a.c))
		*p = 7
	}
	return false
}

fn (a Node) + (b Node) Node {
	unsafe {
		mut p := &int(voidptr(a.c))
		*p = 7
	}
	return a
}

fn check_lt(h Node, k Node) {
	a := h.c.v
	found := k < h
	assert h.c.v == a
}

fn check_eq(h Node, k Node) {
	a := h.c.v
	found := k == h
	assert h.c.v == a
}

fn check_plus(h Node, k Node) {
	a := h.c.v
	z := k + h
	assert h.c.v == a
}

'
	},
	ImplicitCase{
		label:  'nested struct default in a literal'
		lines:  [37]
		source: 'struct Cell {
mut:
	v int
}

const the_cell = &Cell{
	v: 1
}

fn compute() int {
	unsafe {
		mut p := &int(voidptr(the_cell))
		*p = 7
	}
	return 3
}

struct Inner {
	x int = compute()
}

struct Box[T] {
	v     T
	inner Inner
}

struct H {
	c &Cell
	n int
}

fn check(h H) {
	a := h.c.v
	b := Box[int]{
		v: 1
	}
	assert h.c.v == a
}

'
	},
	ImplicitCase{
		label:  'embedded struct default in a literal'
		lines:  [37]
		source: 'struct Cell {
mut:
	v int
}

const the_cell = &Cell{
	v: 1
}

fn compute() int {
	unsafe {
		mut p := &int(voidptr(the_cell))
		*p = 7
	}
	return 3
}

struct Inner {
	x int = compute()
}

struct Box[T] {
	Inner
	v T
}

struct H {
	c &Cell
	n int
}

fn check(h H) {
	a := h.c.v
	b := Box[int]{
		v: 1
	}
	assert h.c.v == a
}

'
	},
	ImplicitCase{
		label:  'generic argument default in a literal'
		lines:  [34]
		source: 'struct Cell {
mut:
	v int
}

const the_cell = &Cell{
	v: 1
}

fn compute() int {
	unsafe {
		mut p := &int(voidptr(the_cell))
		*p = 7
	}
	return 3
}

struct Inner {
	x int = compute()
}

struct Box[T] {
	v T
}

struct H {
	c &Cell
	n int
}

fn check(h H) {
	a := h.c.v
	b := Box[Inner]{}
	assert h.c.v == a
}

'
	},
	ImplicitCase{
		label:  'interpolated default in a literal'
		lines:  [41]
		source: "struct Cell {
mut:
	v int
}

const the_cell = &Cell{
	v: 1
}

struct Tag {
	k int
}

fn (t Tag) str() string {
	unsafe {
		mut p := &int(voidptr(the_cell))
		*p = 7
	}
	return 'tag'
}

const tag = Tag{
	k: 1
}

struct Box[T] {
	v    T
	name string = '\${tag}'
}

struct H {
	c &Cell
	n int
}

fn check(h H) {
	a := h.c.v
	b := Box[int]{
		v: 2
	}
	assert h.c.v == a
}

"
	},
	ImplicitCase{
		label:  'array elements with defaults'
		lines:  [30]
		source: 'struct Cell {
mut:
	v int
}

const the_cell = &Cell{
	v: 1
}

fn compute() int {
	unsafe {
		mut p := &int(voidptr(the_cell))
		*p = 7
	}
	return 3
}

struct Inner {
	x int = compute()
}

struct H {
	c &Cell
	n int
}

fn check(h H) {
	a := h.c.v
	arr := []Inner{len: 2}
	assert h.c.v == a
}

'
	},
	ImplicitCase{
		label:  'omitted nested field of a modeled literal'
		lines:  [37]
		source: 'struct Cell {
mut:
	v int
}

const the_cell = &Cell{
	v: 1
}

fn compute() int {
	unsafe {
		mut p := &int(voidptr(the_cell))
		*p = 7
	}
	return 3
}

struct Inner {
	x int = compute()
}

struct Outer {
	inner Inner
	n     int
}

struct H {
	c &Cell
	n int
}

fn check(h H) {
	a := h.c.v
	o := Outer{
		n: 1
	}
	assert h.c.v == a
}

'
	},
	ImplicitCase{
		label:  'generic element named like a struct'
		lines:  [16]
		source: 'struct T {
	x u8
}

struct Big {
	x int
}

struct Box[T] {
	items []T
	n     int
}

fn check(b Box[Big]) {
	if b.items.len > 0 {
		assert b.items[0].x <= 255
	}
}

'
	},
	ImplicitCase{
		label:  'generic map value named like a struct'
		lines:  [16]
		source: "struct T {
	x u8
}

struct Big {
	x int
}

struct Reg[T] {
	m map[string]T
	n int
}

fn check(r Reg[Big]) {
	v := r.m['a'] or { return }
	assert v.x <= 255
}

"
	},
	ImplicitCase{
		label:  'in with an overloaded =='
		lines:  [27]
		source: 'struct Cell {
mut:
	v int
}

struct Node {
	c &Cell
	k int
}

fn (a Node) == (b Node) bool {
	unsafe {
		mut p := &int(voidptr(a.c))
		*p = 7
	}
	return false
}

struct S {
	items []Node
	c     &Cell
}

fn check(s S, k Node) {
	a := s.c.v
	found := k in s.items
	assert s.c.v == a
}

'
	},
]

struct ImplicitCase {
	label  string
	lines  []int
	source string
}

fn test_code_that_runs_implicitly_has_effects() ! {
	config := opaque_reads_config() or { return }
	for case in implicit_code_cases {
		program := generate_partial('implicit.c.v', case.source, 64)!
		for line in case.lines {
			goals := program.obligations.filter(it.line == line
				&& it.description.starts_with('assertion'))
			mut proved := 0
			for goal in goals {
				if check(goal, config)!.status == .proved { proved++ }
			}
			assert goals.len == 0 || proved < goals.len, '${case.label}: line ${line}'
		}
	}
}

const enum_argument_source = 'enum Status {
	ok
	not_found
	gone
}
fn C.vtest_status(s Status) int
fn C.fflush(f voidptr) int
fn send() int {
	return C.vtest_status(.not_found)
}
fn known(s Status) bool {
	return s in [.ok, .not_found, .gone]
}
fn not_gone(s Status) {
	assert s in [.ok, .not_found]
}
fn flush() int {
	return C.fflush(C.stdout) + int(C.EOF) * 0
}
'

fn test_enum_arguments_literal_membership_and_c_globals() ! {
	program := generate_partial('enums.c.v', enum_argument_source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	config := opaque_reads_config() or { return }
	assert statuses(program, 'not_gone', config)! == [Status.disproved]
}

fn test_returns_of_ierror_calls_fail_the_function() ! {
	program := generate_partial('errors.v', 'fn fail(n int) IError {
	for {}
}
fn parse(n int) !int {
	if n < 0 || n > 1000 {
		return fail(n)
	}
	return n * 2
}
fn user(n int) int {
	x := parse(n) or { return -1 }
	assert x >= 0
	return x
}
fn wrong(n int) int {
	x := parse(n) or { return -1 }
	assert x < 0
	return x
}
', 64)!
	for skipped in program.skipped {
		assert skipped.function_name == 'fail', skipped.str()
	}
	config := opaque_reads_config() or { return }
	assert statuses(program, 'user', config)! == [Status.proved]
	assert statuses(program, 'wrong', config)! == [Status.disproved]
}

// Programs from a soundness audit of initializers and membership. Each
// `check` has an assertion that fails at run time.
const initializer_audit_cases = {
	'init that does not run for length 0': 'fn check(arr []int, i int, n int) {
	if n < 0 || n > 10 {
		return
	}
	a := []int{len: n, init: arr[i]}
	assert i < arr.len
}
'
	'it as the index of a dynamic init':   'fn check() {
	it := 0
	a := []int{len: 3, init: it}
	assert a[2] == 0
}
'
	'C macro in an init':                  'fn check() {
	a := []int{len: 3, init: int(C.VAUDIT_NEXT)}
	assert a[0] == a[2]
}
'
	'membership stopping at a match':      'fn check(arr []int, i int) {
	x := 1
	mut found := false
	if x in [1, arr[i]] {
		found = true
	}
	assert i < arr.len
}
'
}

fn test_initializers_and_membership_never_assume_skipped_code() ! {
	config := opaque_reads_config() or { return }
	for label, source in initializer_audit_cases {
		program := generate_partial('initializers.c.v', source, 64)!
		if program.skipped.any(it.function_name == 'check') { continue }
		results := statuses(program, 'check', config)!
		assert results.len > 0, label
		assert !results.all(it == .proved), label
	}
}

const forwarding_source = 'struct Node {
	v int
}
fn inner(x int) !int {
	if x < 0 {
		return error("negative")
	}
	return x
}
fn outer(x int) !int {
	return inner(x)
}
fn user(x int) int {
	y := outer(x) or { return -1 }
	assert y >= 0
	return y
}
fn null_node(n &Node) bool {
	return n == unsafe { nil }
}
fn parts(n int) []int {
	return [n, n + 1]
}
fn literal_loop(a int, b int) int {
	mut s := 0
	for x in [a, b] {
		if x > 0 && x < 10 {
			s += x
		}
	}
	assert s < 20
	return s
}
fn call_loop(n int) int {
	mut s := 0
	for x in parts(n) {
		if x == 0 {
			s++
		}
	}
	return s
}
'

fn test_forwarded_results_nil_references_and_loops_over_values() ! {
	program := generate_partial('forwarding.v', forwarding_source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	config := opaque_reads_config() or { return }
	assert statuses(program, 'user', config)! == [Status.proved]
	assert statuses(program, 'literal_loop', config)! == [Status.proved]
}

const round16_source = 'struct Foo {
	x int
}
fn takes(x ?int) int {
	return 1
}
fn sizes() {
	a := sizeof(int)
	assert a == 8
	b := sizeof(Foo)
	_ = b
	_ := takes(none)
}
fn order() {
	mut a := [3, 1, 2]
	a.sort()
	assert a.len == 3
	b := a.reverse()
	assert b.len == 3
}
fn sorted_first() {
	mut a := [3, 1, 2]
	a.sort()
	assert a[0] == 3
}
fn first_flag(attrs []string) bool {
	for attr in attrs {
		if attr.len > 0 && attr[0] == `-` {
			return true
		}
	}
	return false
}
'

fn test_sizes_discards_none_arguments_and_reordering() ! {
	program := generate_partial('round16.v', round16_source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	config := opaque_reads_config() or { return }
	assert statuses(program, 'sizes', config)!.all(it == .proved)
	assert statuses(program, 'order', config)!.all(it == .proved)
	assert statuses(program, 'sorted_first', config)! == [Status.disproved]
}

// Programs from a soundness audit of comparators and strings that become
// unmodeled. Each `check` has an assertion that fails at run time.
const string_escape_cases = {
	'closure comparator writing a capture': 'fn check() {
	mut a := [3, 1, 2]
	mut arr := [0, 0]
	a.sort_with_compare(fn [mut arr] (x &int, y &int) int {
		arr[0] = 9
		return *x - *y
	})
	assert arr[0] == 0
}
'
	'comparator built by a call':           'struct C {
mut:
	n int
}
fn cmpf(x &int, y &int) int {
	return *x - *y
}
fn make_cmp(mut c C) fn (&int, &int) int {
	c.n = 9
	return cmpf
}
fn check() {
	mut a := [3, 1, 2]
	mut c := C{}
	a.sort_with_compare(make_cmp(mut c))
	assert c.n == 0
}
'
	'string in a struct written by C':      'fn C.set_str_first(p voidptr, c u8)
struct Box[T] {
	v T
}
fn g(b Box[string]) {
	C.set_str_first(&b.v, 88)
}
fn check(x string) {
	t := x + "bc"
	g(Box[string]{
		v: t
	})
	assert t[0] == x[0]
}
'
	'string bytes written by unseen code':  'fn g(s string) {
	unsafe {
		s.str[0] = 88
	}
}
fn check(x string) {
	t := x + "bc"
	g(t)
	assert t[0] == 98 || x.len > 0
}
'
}

fn test_comparators_and_unmodeled_strings_keep_their_effects() ! {
	config := opaque_reads_config() or { return }
	for label, source in string_escape_cases {
		program := generate_partial('strings.c.v', source, 64)!
		if program.skipped.any(it.function_name == 'check') { continue }
		results := statuses(program, 'check', config)!
		assert results.len > 0, label
		assert !results.all(it == .proved), label
	}
}

const round17_source = '__global g_count int
fn sum3(a []int) int {
	if a.len != 3 {
		return 0
	}
	mut s := 0
	for i := 0; i < a.len; i++ {
		if a[i] < 0 || a[i] > 100 {
			continue
		}
		s += a[i]
	}
	assert s <= 300
	return s
}
fn skip_one() {
	mut n := 0
	for i := 0; i < 3; i++ {
		if i == 1 {
			continue
		}
		n++
	}
	assert n == 2
}
fn first_zero(a []int) int {
	if a.len > 4 {
		return -1
	}
	mut i := 0
	for {
		if i >= a.len {
			break
		}
		if a[i] == 0 {
			return i
		}
		i++
	}
	return -1
}
fn global_twice() {
	a := g_count
	assert a == g_count
}
fn escapes() {
	s := "a\\nb\\x41"
	assert s.len == 4
	assert s[1] == 10
	assert s[3] == 65
}
'

fn test_c_style_loops_globals_and_escaped_literals() ! {
	program := generate_partial('round17.v', round17_source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	config := opaque_reads_config() or { return }
	assert statuses(program, 'sum3', config)! == [Status.proved]
	assert statuses(program, 'skip_one', config)! == [Status.proved]
	// Two reads of a global can differ.
	assert statuses(program, 'global_twice', config)! == [Status.disproved]
	assert statuses(program, 'escapes', config)!.all(it == .proved)
}

fn test_reads_of_unmodeled_globals_are_never_shared() ! {
	// Another thread can change a global between two reads.
	program := generate_partial('globals.v', 'struct Point {
	x int
}
__global g_arr []int
__global g_pt Point
fn check_len() {
	assert g_arr.len == g_arr.len
}
fn check_field() {
	a := g_pt.x
	b := g_pt.x
	assert a == b
}
', 64)!
	config := opaque_reads_config() or { return }
	for name in ['check_len', 'check_field'] {
		if program.skipped.any(it.function_name == name) { continue }
		assert !statuses(program, name, config)!.all(it == .proved), name
	}
}

const round18_source = 'struct Node {
mut:
	v    int
	next &Node = unsafe { nil }
}
struct Cell {
mut:
	x int
}
struct Holder {
mut:
	cell &Cell = unsafe { nil }
}
fn days() int {
	names := ["Mon", "Tue", "Wed"]
	assert names.len == 3
	return names.len
}
fn copy_text(s string) string {
	t := s.clone()
	assert t.len == s.len
	return t
}
fn alloc() &Node {
	return &Node{
		v: 3
	}
}
fn is_eof(ch int) bool {
	return ch == C.EOF
}
fn through_alias(h Holder) {
	mut c := Cell{}
	keep(voidptr(&c))
	c.x = 1
	mut p := h.cell
	p.x = 2
	assert c.x == 1
}
fn keep(p voidptr) {
	for {}
}
'

fn test_string_arrays_heap_literals_c_constants_and_unmodeled_writes() ! {
	program := generate_partial('round18.c.v', round18_source, 64)!
	for skipped in program.skipped {
		assert skipped.function_name == 'keep', skipped.str()
	}
	config := opaque_reads_config() or { return }
	assert statuses(program, 'days', config)! == [Status.proved]
	assert statuses(program, 'copy_text', config)! == [Status.proved]
	// `h.cell` can point to `c`, which escaped through `keep`.
	assert statuses(program, 'through_alias', config)! == [Status.disproved]
}

// Programs from a soundness audit of writes into unmodeled memory. Each
// `check` has an assertion that fails at run time.
const unmodeled_write_cases = {
	'string parameter written through a kept pointer': 'struct Holder {
mut:
	buf &u8 = unsafe { nil }
}
fn check(s string, mut h Holder) {
	if s.len == 0 {
		return
	}
	x := s[0]
	unsafe {
		h.buf[0] = 122
	}
	assert s[0] == x
}
'
	'copy of an escaped string':                       'struct Holder {
mut:
	text string
	buf  &u8 = unsafe { nil }
}
fn check(mut h Holder, s string) {
	if s.len == 0 {
		return
	}
	h.text = s
	t := s
	x := t[0]
	h.buf = h.text.str
	unsafe {
		h.buf[0] = 122
	}
	assert t[0] == x
}
'
	'map in an array literal':                         'struct Holder {
mut:
	ms []map[string]int
}
fn poke(mut h Holder) {
	if h.ms.len == 0 {
		return
	}
	h.ms[0]["a"] = 9
}
fn check(mut h Holder) {
	mut m := {
		"a": 1
	}
	h.ms = [m]
	poke(mut h)
	assert m["a"] == 1
}
'
	'C constant wider than the other side':            'fn check(x i32) {
	if x != 2147483647 {
		return
	}
	assert !(x < C.BIGV)
}
'
}

fn test_writes_into_unmodeled_memory_and_c_constants_stay_sound() ! {
	config := opaque_reads_config() or { return }
	for label, source in unmodeled_write_cases {
		program := generate_partial('unmodeled_writes.c.v', source, 64)!
		if program.skipped.any(it.function_name == 'check') { continue }
		results := statuses(program, 'check', config)!
		assert results.len > 0, label
		assert !results.all(it == .proved), label
	}
}

fn test_element_writes_to_unmodeled_arrays_are_bounds_checked() ! {
	program := generate_partial('unmodeled_bounds.v', 'struct Holder {
mut:
	items []int
}
fn put(mut h Holder, i int) {
	h.items[i] = 1
}
', 64)!
	assert program.obligations.any(it.function_name == 'put' && it.description.contains('in bounds'))
}

fn test_enum_fields_and_chains_of_unmodeled_values() ! {
	program := generate_partial('enum_fields.v', 'enum Kind {
	mouse_down
	mouse_up
}
struct Event[T] {
	typ  Kind
	data T
}
struct State {
	inner Event[int]
}
fn is_down(e Event[int]) bool {
	return e.typ == .mouse_down
}
fn kind_code(e Event[int]) int {
	mut x := 0
	match e.typ {
		.mouse_down { x = 1 }
		.mouse_up { x = 2 }
	}
	assert x != 0
	return x
}
fn chain(s &State) bool {
	inner := s.inner
	return inner.typ == .mouse_up
}
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	config := opaque_reads_config() or { return }
	// An enum value read from memory can be outside its members.
	assert statuses(program, 'kind_code', config)! == [Status.disproved]
}

const nested_array_source = 'fn total(elems [][]u8) i64 {
	mut n := i64(0)
	for e in elems {
		assert e.len >= 0
		n += e.len
	}
	return n
}
fn same(elems [][]u8) {
	if elems.len < 2 {
		return
	}
	assert elems[0].len == elems[1].len
}
fn moved(elems [][]u8, i int, j int) {
	if i < 0 || j < 0 || i >= elems.len || j >= elems.len {
		return
	}
	mut k := i
	a := elems[k].len
	k = j
	assert elems[k].len == a
}
'

// Elements of nested arrays keep their array type, so `e.len` is a fresh
// length that never relates two elements.
fn test_elements_of_nested_arrays_have_lengths() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('nested.v', nested_array_source, 64)!
	for name in ['total', 'same', 'moved'] {
		assert !program.skipped.any(it.function_name == name), name
	}
	assert statuses(program, 'same', config)!.any(it != .proved)
	assert statuses(program, 'moved', config)!.any(it != .proved)
}

const alias_result_source = 'type Dur = i64
fn (d Dur) half() i64 {
	return i64(d) / 2
}
fn C.elapsed() Dur
fn check() i64 {
	h := C.elapsed().half()
	assert h == 0
	return h
}
'

// An unknown result of an alias type, such as `time.Duration`, keeps the
// alias, so its methods resolve.
fn test_unknown_results_keep_their_alias() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('alias_result.c.v', alias_result_source, 64)!
	assert !program.skipped.any(it.function_name == 'check')
	assert statuses(program, 'check', config)!.any(it != .proved)
}

const range_receiver_source = 'type Small = int in 0..10
fn (s Small) pick() int {
	a := [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]
	return a[int(s)]
}
fn C.get_big() Small
fn check() int {
	x := C.get_big()
	return x.pick()
}
'

// V checks a range-typed receiver when the method is entered, so an unknown
// value of a range alias cannot call its methods as an abstract call.
fn test_unknown_range_receivers_are_not_abstract() ! {
	program := generate_partial('range_receiver.c.v', range_receiver_source, 64)!
	assert program.skipped.any(it.function_name == 'check')
}

const call_loop_source = 'fn make() []int {
	return [1, 2]
}
fn check() {
	mut seen := []int{}
	for x in make() {
		seen << x
	}
	assert seen.len < 3 || seen[0] == 1
}
'

// A loop over a call result whose body writes reads unknown elements: a
// shared buffer can change between iterations.
fn test_loops_over_call_results_that_the_body_writes() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('call_loop.v', call_loop_source, 64)!
	assert !program.skipped.any(it.function_name == 'check')
	assert statuses(program, 'check', config)!.any(it != .proved)
}

const slice_loop_source = 'fn count(a []int) int {
	if a.len == 0 || a.len > 4 {
		return 0
	}
	mut n := 0
	for _ in a[1..] {
		n++
	}
	assert n == a.len - 1
	return n
}
fn check(mut a []int) {
	if a.len != 3 || a[2] != 5 {
		return
	}
	for i, e in a[1..] {
		a[2] = 9
		if i == 1 {
			assert e == 5
		}
	}
}
'

// A loop over a slice has the slice's length; its elements are unknown, as
// the body can write the shared buffer.
fn test_loops_over_slices() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('slice_loop.v', slice_loop_source, 64)!
	for name in ['count', 'check'] {
		assert !program.skipped.any(it.function_name == name), name
	}
	assert statuses(program, 'count', config)!.all(it == .proved)
	assert statuses(program, 'check', config)!.any(it != .proved)
}

const map_loop_source = 'struct Set {
	elements map[string]bool
	counts   map[int]int
}
fn total(s Set) int {
	mut n := 0
	for k, _ in s.elements {
		if k.len > 0 && n < 1000 {
			n++
		}
	}
	return n
}
fn check(s Set) {
	for k, v in s.counts {
		assert v == k
	}
}
'

// `for k, v in m` over an unmodeled map binds unknown keys and values.
fn test_loops_over_unmodeled_maps() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('map_loop.v', map_loop_source, 64)!
	for name in ['total', 'check'] {
		assert !program.skipped.any(it.function_name == name), name
	}
	assert statuses(program, 'check', config)!.any(it != .proved)
}

const slice_bound_effect_source = 'fn grow(mut a []int) int {
	a << 9
	return 0
}
fn check(mut a []int) {
	if a.len != 2 {
		return
	}
	mut n := 0
	for _ in a[(grow(mut a) & 0)..] {
		n++
	}
	assert n == 2
}
'

// A slice bound that writes the array, as `a[f(mut a)..]`, is evaluated
// before V slices the array, so the loop is rejected.
fn test_slice_loop_bounds_that_write_are_rejected() ! {
	program := generate_partial('slice_bound.v', slice_bound_effect_source, 64)!
	assert program.skipped.any(it.function_name == 'check')
}

const embedded_field_source = 'struct Options {
	pretty bool
	depth  int
}
struct Enc {
	Options
	out []u8
}
fn C.get_enc() &Enc
fn depth_of() int {
	e := C.get_enc()
	if e.pretty {
		return e.depth
	}
	return 0
}
fn whole() bool {
	e := C.get_enc()
	o := e.Options
	_ = o
	return e.pretty
}
fn check() {
	e := C.get_enc()
	assert e.depth == 0
}
'

// Fields of an embedded struct are promoted, as in V, and the embedded value
// itself is read by its type name; both are unknown.
fn test_fields_of_embedded_structs_of_unmodeled_values() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('embedded.c.v', embedded_field_source, 64)!
	for name in ['depth_of', 'whole', 'check'] {
		assert !program.skipped.any(it.function_name == name), name
	}
	assert statuses(program, 'check', config)!.any(it != .proved)
}

const fallible_mut_source = 'struct Pool {
mut:
	free []int
	n    int
}
fn (mut p Pool) take() !int {
	if p.free.len == 0 {
		return error("empty")
	}
	p.n++
	return p.free[0]
}
fn use(mut p Pool) !int {
	x := p.take()!
	return x
}
fn check(mut p Pool) {
	p.n = 5
	_ := p.take() or { 0 }
	assert p.n == 5
}
'

// A fallible call with `mut` arguments goes through its signature: the
// arguments get fresh values.
fn test_fallible_calls_with_mut_arguments() ! {
	config := opaque_reads_config() or { return }
	program := generate_partial('fallible_mut.v', fallible_mut_source, 64)!
	for name in ['use', 'check'] {
		assert !program.skipped.any(it.function_name == name), name
	}
	assert statuses(program, 'check', config)!.any(it != .proved)
}

const fallible_invariant_source = 'struct Span {
mut:
	lo int
	hi int
} invariant lo >= 0 && hi >= lo && hi - lo < 3
fn (mut s Span) width() !int {
	a := [0, 1, 2]
	return a[s.hi - s.lo]
}
fn check() int {
	mut s := Span{
		lo: 0
		hi: 1
	}
	s.hi = 10
	x := s.width() or { 0 }
	return x
}
'

// The callee's proof assumes a struct invariant of its arguments, which only
// an expanded call checks, so such a fallible call is not abstract.
fn test_fallible_calls_with_invariant_arguments_are_not_abstract() ! {
	program := generate_partial('fallible_invariant.v', fallible_invariant_source, 64)!
	assert program.skipped.any(it.function_name == 'check')
}
