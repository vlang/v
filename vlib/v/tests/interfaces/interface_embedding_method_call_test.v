fn test_interface_embedding_method_call() {
	mut window := &Window{}
	btn := &Button{}
	window.initables << btn
	window.run()
}

@[heap]
pub struct Window {
mut:
	initables []Initable
	popview   PopView = DummyPopup{}
}

interface Initable {
mut:
	init(&Window)
}

interface Drawable {
	draw()
}

pub fn (mut window Window) run() {
	for mut i in window.initables {
		i.init(window)
	}
	for wd in window.initables {
		if wd is Drawable {
			d := wd as Drawable
			d.draw()
		}
	}
	window.popview.draw()
}

struct DummyPopup {}

fn (d DummyPopup) draw() {}

interface PopView {
	Drawable
}

@[heap]
pub struct Button {
mut:
	window &Window = unsafe { nil }
}

pub fn (mut b Button) init(window &Window) {
	b.window = window
}

pub fn (b Button) draw() {
	g := b.window.initables
	println(g.len)
	assert g.len == 1
}

fn test_interface_embedding_complex() {
	mut win := &LayoutWindow{}
	ll := &LinearLayout{}
	win.initables << ll
	win.init()
}

//----------------------------------

@[heap]
pub struct LayoutWindow {
mut:
	initables []LayoutInitable
}

interface LayoutInitable {
	get_ptr()
mut:
	init(&LayoutWindow)
}

fn (mut w LayoutWindow) init() {
	for mut i in w.initables {
		i.init(w)
	}
}

//----------------------------------

pub struct ViewBase {}

pub fn (mut vb ViewBase) init(window &LayoutWindow) {
	dump(@METHOD)
	assert false
}

pub fn (vb ViewBase) get_ptr() {}

//-------------------------------------

@[heap]
pub struct ContainerBase {
	ViewBase
}

// want to execute this method
pub fn (mut cb ContainerBase) init(window &LayoutWindow) {
	dump(@METHOD)
	assert true
}

//--------------------------------------

@[heap]
pub struct LinearLayout {
	ContainerBase
}
