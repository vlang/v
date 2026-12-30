// vtest vflags: -d ownership -gc none

struct Ctx36004 {
	data voidptr
}

struct Worker36004 {
	ctx Ctx36004
mut:
	data voidptr
}

fn (mut w Worker36004) park() {
	x := &w.ctx
	w.data = x.data
}

fn test_copy_voidptr_field_through_local_ref() {
	mut w := Worker36004{}
	w.park()
	assert w.data == unsafe { nil }
}

type Handle36004 = voidptr
type Callback36004 = fn () int

struct Slot36004 {
mut:
	handle Handle36004
	cb     fn () int     = unsafe { nil }
	alias  Callback36004 = unsafe { nil }
}

struct Slots36004 {
	src Slot36004
mut:
	dst Slot36004
}

fn answer36004() int {
	return 42
}

fn (mut s Slots36004) copy_fields() {
	x := &s.src
	s.dst.handle = x.handle
	s.dst.cb = x.cb
	s.dst.alias = x.alias
}

fn test_copy_function_field_to_new_local_through_local_ref() {
	slot := Slot36004{
		cb:    answer36004
		alias: answer36004
	}
	x := &slot
	f := x.cb
	g := x.alias
	assert f() == 42
	assert g() == 42
	assert slot.cb() == 42
}

fn test_copy_function_and_aliased_fields_to_field_through_local_ref() {
	number := 7
	mut s := Slots36004{
		src: Slot36004{
			handle: voidptr(&number)
			cb:     answer36004
			alias:  answer36004
		}
	}
	s.copy_fields()
	assert s.dst.handle == voidptr(&number)
	assert s.dst.cb() == 42
	assert s.dst.alias() == 42
}

fn test_copy_through_chained_local_refs() {
	mut target := Ctx36004{}
	w := Worker36004{
		ctx: Ctx36004{}
	}
	x := &w
	y := &x.ctx
	target = Ctx36004{
		data: y.data
	}
	data := y.data
	assert data == target.data
}
