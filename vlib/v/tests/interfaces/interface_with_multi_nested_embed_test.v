fn test_nested_embedding_dispatches_layout_through_container() {
	mut win := &Window{}
	mut ll := &LinearLayout{}
	mut lbl := &Label{
		x: 10
		y: 20
	}

	ll.add(mut lbl)
	win.add(mut ll)

	win.init()
}

@[heap]
pub struct Window {
mut:
	initables []&Initable
}

interface Initable {
mut:
	init(&Window)
}

pub fn (mut w Window) add(mut initable Initable) {
	w.initables << initable
}

interface Container {
mut:
	layout()
}

fn (mut w Window) init() {
	for wd in w.initables {
		if wd is Container {
			mut c := unsafe { wd }
			c.layout()
		}
	}
}

pub struct Rect {
mut:
	x int
	y int
}

pub fn (r Rect) get_pos() (int, int) {
	return r.x, r.y
}

pub struct LayoutBase {
	Rect
}

pub struct Base {
	LayoutBase
}

pub fn (mut b Base) init(window &Window) {}

@[heap]
pub struct Label {
	Base
}

pub interface Layoutable {
	get_pos() (int, int)
}

@[heap]
pub struct LinearLayout {
	Base
mut:
	layoutables []Layoutable
}

pub fn (mut ll LinearLayout) add(mut l Layoutable) {
	ll.layoutables << l
}

pub fn (mut ll LinearLayout) layout() {
	for mut wl in ll.layoutables {
		x, y := wl.get_pos()
		println('${x}, ${y}')
		assert x == 10
		assert y == 20
	}
}

fn test_nested_embedding_accumulates_layout_position() {
	mut ll := &PositionLayout{}
	mut lbl := &PositionLabel{
		x: 10
		y: 20
	}
	ll.add(mut lbl)

	println(ll)

	assert ll.x == 10
	assert ll.y == 20
}

pub struct PositionBase {
	LayoutBase
}

pub fn (mut b PositionBase) init() {}

@[heap]
pub struct PositionLabel {
	PositionBase
}

pub interface PositionLayoutable {
	get_pos() (int, int)
mut:
	init()
}

@[heap]
pub struct PositionLayout {
	PositionBase
mut:
	layoutables []PositionLayoutable
}

pub fn (mut ll PositionLayout) add(mut l PositionLayoutable) {
	x, y := l.get_pos()
	ll.x += x
	ll.y += y
}

interface NodeInterface {
mut:
	node_type NodeType
	node_name string
}

enum NodeType {
	none
}

struct Node {
mut:
	// removing this field works makes `InterfaceNode(x).node_name.len` below work as expected
	node_type NodeType
	node_name string
}

struct Element {
	Node
}

struct HTMLElement {
	Element
}

fn test_nested_embedding_reads_fields_through_interface() {
	x := &HTMLElement{}
	struct_name_len := x.node_name.len
	interface_name_len := NodeInterface(x).node_name.len
	println('struct: ${struct_name_len}')
	assert struct_name_len == 0
	println('interface: ${interface_name_len}')
	assert interface_name_len == 0
}
