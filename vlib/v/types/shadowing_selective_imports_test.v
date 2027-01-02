module types

import os
import v.flat
import v.parser
import v.pref

// The uses of selected types in the sample are marked with `@`: the first program reads `@Item` as
// `Item`, and the second as `value.Item`. Both must have the same tree before the checker runs.
// The parser has a tree of another shape for a few uses of a qualified type that mean the same:
// `&Box[int]{}`, `&Box[int](p)`, `$zero(Item)`, `$new(Item)`, a match branch `Color.red` and the text of `dump(Item{})`. The program in
// vlib/v/tests/selective_import_shadows_local_module_type/ uses those.
const sample_imports = ['import value { Box, Color, Item, Num, Shape }', 'import value']

const sample_local_types = 'module other

struct Item {
	k int
}

struct Box[T] {
	v T
}

enum Color {
	blue
}

type Num = int

interface Shape {
	side() int
}
'

const sample_value_types = 'module value

pub struct Item {
pub mut:
	k string
}

pub struct Box[T] {
pub mut:
	v T
}

pub enum Color {
	red
	green
}

pub type Num = string

pub interface Shape {
	side() string
}
'

const sample = r"
struct Fields {
	@Item
	@Box[int]
	plain   @Item
	pointer &@Item
	option  ?@Item
	list    []@Item
	named   map[string]@Box[@Item]
	fixed   [2]@Item
	call    fn (@Item, mut @Item) !@Item
	channel chan @Item
	shape   shared @Item
	color   @Color = .green
	item    @Item  = @Item{
		k: 'a'
	}
	nested struct {
		item @Item = @Item{}
		deep struct {
			color @Color = @Color.red
			boxes []@Box[@Item]
		}
	}
	either union {
		item  @Item
		color @Color
	}
}

struct Generic[T] {
	v     T
	item  @Item
	boxes []@Box[T]
	inner struct {
		item @Item
		v    T
	}
}

struct Child implements @Shape {
	side string
}

struct Recursive[T @Shape] {
	v T
}

enum Backed as @Num {
	a
}

fn C.native(item &@Item, count int) &@Item

union Plain {
	item @Item
}

interface Embedding {
	@Shape
	n    int
	item @Item
	get(item @Item, count int) ?@Item
}

type Either = @Item | @Box[int] | @Box[@Item] | []@Item | string
type Alias = @Item
type Returning = fn () @Item
type Callback = fn (@Item) (@Item, int)

const constant_item = @Item{}
const constant_items = [@Item{}, @Item{}]
const constant_color = @Color.green
const constant_fixed = [2]@Item{}!
const constant_num = @Num('q')

__global global_item @Item
__global global_color = @Color.red

fn (f Fields) method(item @Item) @Item {
	return item
}

fn constrained[T @Shape](v T) @Item {
	return @Item{}
}

fn anonymous(v struct { item @Item }) struct { item @Item color @Color } {
	return struct {
		item: v.item
		color: @Color.green
	}
}

fn results(mut a @Item, b ...@Item) !(@Item, ?@Box[@Item], int) {
	return @Item{}, @Box[@Item]{}, 1
}

fn expressions(either Either, color @Color, shape @Shape, mut ptr @Item) {
	empty := @Item{}
	short := @Item{'a'}
	named := @Item{
		k: 'a'
	}
	updated := @Item{
		...named
		k: 'b'
	}
	reference := &@Item{}
	heap := &@Item{}
	box := @Box[@Item]{
		v: @Item{}
	}
	nested_box := @Box[@Box[int]]{}
	qualified := Generic[@Item]{}
	embedded := Fields{
		Item: @Item{}
	}
	selected := embedded.Item
	a := []@Item{}
	b := []@Item{len: 2, cap: 3, init: @Item{}}
	c := [2]@Item{}
	d := [2]@Item{init: @Item{}}
	e := [@Item{}, @Item{}]!
	f := [][]@Item{}
	g := map[string]@Item{}
	h := map[string]map[int]@Item{}
	i := {
		'a': @Item{}
	}
	j := chan @Item{cap: 1}
	k := [@Color.red, .green]
	l := []&@Item{}
	m := []?@Item{}
	n := @Num('x')
	o := &@Item(unsafe { nil })
	p := ?@Item(none)
	q := ?@Item(@Item{})
	r := unsafe { @Color(1) }
	s := Either(@Item{})
	t := []@Item([@Item{}])
	u := shape as @Item
	v := either as @Box[int]
	w := either as @Box[@Item]
	x := sizeof(@Item) + sizeof[@Item]() + sizeof(@Box[int])
	y := typeof[@Item]().name + typeof[@Box[int]]().name + typeof[[]@Item]().name
	z := typeof(@Item{}).name + typeof(@Color.red).name
	aa := isreftype[@Item]() || isreftype(@Item)
	bb := __offsetof(@Item, k)
	cc := 1
	dd := 2
	ee := $new([]@Item)
	ff := $zero([]@Item)
	gg := @Color.from('red') or { @Color.green }
	hh := @Item.make()
	ii := @Item.make
	jj := @Box[int].make()
	kk := @Box.make(1)
	ll := generic[@Item](@Item{})
	mm := generic[@Box[@Item]]()
	nn := module_call.generic[@Item](1)
	oo := ptr.method[@Item](@Item{})
	pp := json.decode(@Item, '{}')
	qq := json2.decode[[]@Item]('')
	rr := either is @Item || either !is @Box[int] || either is []@Item
	ss := either in [@Item, @Box[int]]
	tt := either !in [@Item, string]
	uu := color == @Color.green || color in [@Color.red, .green]
	vv := '${@Item{}.k} ${@Color.green:10} ${generic[@Item]()}'
	ww := fn [a] (item @Item) ?@Item {
		return @Item{}
	}
	xx := a.map(@Item{ k: it.k }).filter(it is @Item).map(|item| @Item{ k: item.k })
	yy := if either is @Item { @Color.red } else { @Color.green }
	zz := spawn fn (item @Item) @Item { return item }(@Item{})
	shared ab := @Item{}
	mut ac := struct {
		item: @Item{}
		color: @Color.red
	}
	ad := dump(a)
	ae := int(@Color.green) | int(@Color.red)
	af := *ptr == @Item{}
	ag := [1, 2]!.len + @Box[int]{ v: 1 }.v
	ah := $embed_file('x')
	ai := fn () @Box[int] { return @Box[int]{} }()
	aj := go generic[@Item]()
	ak_ := &[]@Item{}
	al_ := ?[]@Item{}
	am_ := []thread @Item{}
	an_ := @Box[fn (@Item) @Color]{}
	ao_ := @Box[@Item].make()
	ap_ := sizeof(&@Item) + sizeof([]@Box[@Item])
	aq_ := (@Item{}).k + @Item{}.k + @Box[int]{}.v.str()
	ar_ := if as_ := maybe[@Item]() { as_ } else { @Item{} }
	at_ := match color { .red { @Item{} } else { @Item{ k: 'x' } } }
	au_ := fn (items ...@Item) []@Box[int] { return [] }
	av_ := [@Item{}, @Item{}].filter(fn (item @Item) bool { return item is @Item })
	aw_ := @Num('a') + @Num('b')
	ax_ := []fn (@Item) int{}
	ay_ := map[@Color]@Item{}
	az_ := {
		@Color.red: @Item{}
	}
	struct Local {
		item @Item
	}
	ba_ := Local{ item: @Item{} }
	_ := @Item{}
	a_, b_ := @Item{}, @Color.red
	ptr = @Item{}
	ptr.Item = @Item{}
	a << @Item{}
	a[0] = @Item{}
	match either {
		@Item { println(either.k) }
		@Box[int] { println(either.v) }
		@Box[@Item], []@Item { println(@Item{}) }
		string {}
	}
	match color {
		.red { println(@Color.red) }
		.green {}
	}
	match mut ptr {
		@Item {}
		else {}
	}
	match typeof(ptr).idx {
		typeof[@Item]().idx {}
		else {}
	}
	$if ptr is @Item {
		println(@Item{})
	} $else $if ptr is @Box[int] || ptr !is @Num {
		println(1)
	}
	$match ptr {
		@Item { println(1) }
		@Box[int] { println(2) }
		$else {}
	}
	$for field in @Item.fields {
		$if field.typ is @Item {
			println(field.name)
		}
	}
	$for value_ in @Color.values {
		println(value_.name)
	}
	$for method in @Item.methods {
		println(method.name)
	}
	$for variant in Either.variants {
		$if variant.typ is @Item {
		}
	}
	for item in [@Item{}] {
		println(item)
	}
	for ak := (@Item{}).k.len; ak < @Color.red; ak++ {
	}
	for {
		if al := generic[?@Item]() {
			break
		}
	}
	if either is @Item && either.k == 'x' {
	} else if either is @Box[int] {
	}
	rows := sql db {
		select from @Item where k == 'a' limit 1
	}!
	sql db {
		insert named into @Item
		create table @Item
		update @Item set k = 'x' where k == 'y'
		delete from @Item where k == 'z'
	}!
	assert either is @Item, '${@Color.red}'
	defer {
		println(@Item{})
	}
	unsafe {
		am := &@Item(ptr)
		an := malloc(int(sizeof(@Item)))
		ao := @Box[int](ptr)
		ap := *&@Item(ptr)
	}
	lock ab {
		ab.k = @Item{}.k
	}
	select {
		aq := <-j { println(@Item{}) }
		j <- @Item{} {}
	}
	generic(item: @Item{}, color: @Color.red)
	generic(fn (item @Item) {})
	generic(mut ptr, @Color.green)
}
"

fn sample_program(qualified bool, body string) &flat.FlatAst {
	dir := os.join_path(os.vtmp_dir(), 'shadowing_selective_imports_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	mut paths := []string{}
	using := 'module other\n\n${sample_imports[int(qualified)]}\n' +
		body.replace('@', if qualified { 'value.' } else { '' })
	for name, source in {
		'local.v': sample_local_types
		'value.v': sample_value_types
		'using.v': using
	} {
		path := os.join_path(dir, name)
		os.write_file(path, source) or { panic(err) }
		paths << path
	}
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files(paths)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tree := unsafe { a }
	name_shared_imports_in_full(mut tree)
	return tree
}

// described_node has all that later stages read of the node `id` itself.
fn described_node(a &flat.FlatAst, id flat.NodeId) string {
	node := a.node(id)
	operand := if node.value.len == 0 && node.source_value != 0 { 'operand' } else { 'text' }
	ids := [node.generic_constraint_ids(), node.call_type_args(), [
		node.enum_backing_type_id(),
		node.fn_value_type_id(),
	]]
	mut value := flat.written_import_name(node.value_text())
	if node.kind == .field_decl && node.generic_params().len > 0
		&& node.generic_params()[0].contains('e') {
		// The name of an embedded field is shown, without the module that the source does not have.
		value = value.all_after_first('value.')
	}
	mut params := node.generic_params().clone()
	if params.len > 2 && params[0] == '__v_comptime_match' {
		// Without the positions of the patterns.
		params = params.filter(it.int() == 0)
	}
	return '${node.kind} ${operand} `${value}` type `${node.typ_text()}` ${node.op} ${node.is_mut} ${node.flags} ${params} ${ids.map(it.map(flat.source_type_name(it)))}'
}

fn described_tree(a &flat.FlatAst, id flat.NodeId) string {
	children := a.children_of(a.node(id)).map(described_tree(a, it)).join(', ')
	return '${described_node(a, id)} (${children})'
}

// different_trees appends the smallest trees that differ, and returns the number of equal nodes.
fn different_trees(a &flat.FlatAst, a_id flat.NodeId, b &flat.FlatAst, b_id flat.NodeId, mut out []string) int {
	a_children := a.children_of(a.node(a_id))
	b_children := b.children_of(b.node(b_id))
	if described_node(a, a_id) != described_node(b, b_id) || a_children.len != b_children.len {
		out << 'selected:  ${described_tree(a, a_id)}\nqualified: ${described_tree(b, b_id)}'
		return 0
	}
	mut equal := 1
	for i, child in a_children {
		equal += different_trees(a, child, b, b_children[i], mut out)
	}
	return equal
}

// declarations_of_using_file returns the declarations of the last file but for its imports, and the
// anonymous types, which are declared outside the tree of the file.
fn declarations_of_using_file(a &flat.FlatAst) []flat.NodeId {
	first, last := a.file_node_ids[a.file_node_ids.len - 2], a.file_node_ids.last()
	mut ids := a.children_of(a.node(flat.NodeId(last))).filter(a.node(it).kind != .import_decl)
	for i in first .. last {
		if a.nodes[i].kind == .struct_decl && a.nodes[i].value.starts_with('Anon') {
			ids << flat.NodeId(i)
		}
	}
	return ids
}

fn test_selected_types_have_the_tree_of_qualified_types() {
	selected := sample_program(false, sample)
	qualified := sample_program(true, sample)
	selected_ids := declarations_of_using_file(selected)
	qualified_ids := declarations_of_using_file(qualified)
	assert selected_ids.len == qualified_ids.len
	mut different := []string{}
	mut equal := 0
	for i, id in selected_ids {
		equal += different_trees(selected, id, qualified, qualified_ids[i], mut different)
	}
	assert different.join('\n') == ''
	assert equal > 800
}
