module jsondoc

import math

// Changing a document: values made in it, members set and deleted, array items set,
// inserted and removed (docs/design/2.x-json-doc.md, "Changing a document"). Every change
// returns false and changes nothing when it does not apply; none panics.

// doc is the document v lives in: values to put into v are made there (new_string, ...).
pub fn (v Value) doc() &Doc {
	return v.doc
}

// new_null is a null made in d, to put into its arrays and objects; it and the values
// below are valid until d parses again.
pub fn (mut d Doc) new_null() Value {
	return d.made(Node{
		kind: .null
	})
}

// new_bool is b made in d.
pub fn (mut d Doc) new_bool(b bool) Value {
	return d.made(Node{
		kind: .bool
		num:  if b { u64(1) } else { u64(0) }
	})
}

// new_int is i made in d.
pub fn (mut d Doc) new_int(i i64) Value {
	return d.made(Node{
		kind: .int
		num:  u64(i)
	})
}

// new_float is f made in d; null for NaN and the infinities, which JSON has no text for.
pub fn (mut d Doc) new_float(f f64) Value {
	if math.is_nan(f) || math.is_inf(f, 0) {
		return d.new_null()
	}
	return d.made(Node{
		kind: .float
		num:  math.f64_bits(f)
	})
}

// new_string is a copy of s made in d, so s may be a temporary.
pub fn (mut d Doc) new_string(s string) Value {
	return Value{
		doc: unsafe { &d }
		i:   d.copy_string(s)
	}
}

// new_array is an empty array made in d.
pub fn (mut d Doc) new_array() Value {
	return d.made(Node{
		kind: .array
		off:  u32(d.kids.len)
	})
}

// new_object is an empty object made in d.
pub fn (mut d Doc) new_object() Value {
	return d.made(Node{
		kind: .object
		off:  u32(d.kids.len)
	})
}

fn (mut d Doc) made(n Node) Value {
	return Value{
		doc: unsafe { &d }
		i:   d.add(n)
	}
}

fn (mut d Doc) copy_string(s string) u32 {
	if d.strs.cap == 0 {
		d.strs.ensure_cap(64) // cold: once per Doc, so even '' has bytes to point at
	}
	off := u32(d.strs.len)
	unsafe { d.strs.push_many(s.str, s.len) }
	return d.add(Node{
		kind: .string
		n:    u32(s.len)
		off:  off
	})
}

// set makes x the value of the object's member named name, where the first such member
// is, or appends a member name: x when it has none (name is copied). Later members of the
// same name, which parse keeps, are removed: the object ends with one. Replacing
// allocates nothing; appending grows the object's room by doubling.
pub fn (v Value) set(name string, x Value) bool {
	if v.node().kind != .object || !v.takes(x) {
		return false
	}
	n := v.node()
	for i in 0 .. int(n.n) {
		if v.key(i) == name {
			unsafe {
				(&u32(v.doc.kids.data))[n.off + 2 * u32(i) + 1] = x.i
			}
			_ = v.drop(name, u32(i) + 1)
			return true
		}
	}
	mut d := v.mdoc()
	k := d.copy_string(name) // nodes may move: n is not used past here
	d.room(v.i, 2)
	unsafe {
		mut c := &Node(d.nodes.data) + v.i
		mut p := &u32(d.kids.data) + c.off + 2 * c.n
		p[0] = k
		p[1] = x.i
		c.n++
	}
	return true
}

// delete removes every member of the object named name; false when it has none.
pub fn (v Value) delete(name string) bool {
	if v.node().kind != .object {
		return false
	}
	return v.drop(name, 0)
}

// drop removes the object's members named name from member from on.
fn (v Value) drop(name string, from u32) bool {
	mut n := v.node()
	mut p := unsafe { &u32(v.doc.kids.data) + n.off }
	mut o := from
	for i in from .. n.n {
		k := unsafe { p[2 * i] }
		key := Value{
			doc: v.doc
			i:   k
		}.as_string()
		if key != name {
			unsafe {
				p[2 * o] = k
				p[2 * o + 1] = p[2 * i + 1]
			}
			o++
		}
	}
	if o == n.n {
		return false
	}
	n.keep_cap()
	n.n = o
	return true
}

// set_at makes x item i of the array; i must be below len.
pub fn (v Value) set_at(i int, x Value) bool {
	n := v.node()
	if n.kind != .array || i < 0 || i >= int(n.n) || !v.takes(x) {
		return false
	}
	unsafe {
		(&u32(v.doc.kids.data))[n.off + u32(i)] = x.i
	}
	return true
}

// push appends x to the array.
pub fn (v Value) push(x Value) bool {
	return v.insert(v.len(), x)
}

// insert puts x at index i of the array, moving the items from i on up by one; i may be
// len, which appends.
pub fn (v Value) insert(i int, x Value) bool {
	n := v.node()
	if n.kind != .array || i < 0 || i > int(n.n) || !v.takes(x) {
		return false
	}
	mut d := v.mdoc()
	d.room(v.i, 1)
	unsafe {
		mut c := &Node(d.nodes.data) + v.i
		mut p := &u32(d.kids.data) + c.off
		vmemmove(p + i + 1, p + i, (int(c.n) - i) * 4)
		p[i] = x.i
		c.n++
	}
	return true
}

// remove takes item i out of the array, moving the items after it down by one.
pub fn (v Value) remove(i int) bool {
	mut n := v.node()
	if n.kind != .array || i < 0 || i >= int(n.n) {
		return false
	}
	unsafe {
		p := &u32(v.doc.kids.data) + n.off
		vmemmove(p + i, p + i + 1, (int(n.n) - i - 1) * 4)
	}
	n.keep_cap()
	n.n--
	return true
}

// mdoc is v's document to change; Value methods change it in place, as swap does.
@[inline]
fn (v Value) mdoc() &Doc {
	return v.doc
}

// takes reports whether x can go into v: it is of the same document and is not v or a
// container holding v, which would make a cycle that never finishes writing.
fn (v Value) takes(x Value) bool {
	return voidptr(x.doc) == voidptr(v.doc) && !reaches(v.doc, x.i, v.i)
}

fn reaches(d &Doc, x u32, target u32) bool {
	if x == target {
		return true
	}
	n := unsafe { &Node(d.nodes.data) + x }
	if n.kind != .array && n.kind != .object {
		return false
	}
	p := unsafe { &u32(d.kids.data) + n.off }
	step := if n.kind == .object { u32(2) } else { u32(1) }
	for i in u32(0) .. n.n {
		if reaches(d, unsafe { p[step * i + step - 1] }, target) {
			return true
		}
	}
	return false
}

// used is how many kids entries a container's children take: an object member two.
@[inline]
fn (n &Node) used() u32 {
	return if n.kind == .object { 2 * n.n } else { n.n }
}

// cap is a container's room in kids: num, or what it has when parse left num 0.
@[inline]
fn (n &Node) cap() u32 {
	u := n.used()
	return if n.num > u64(u) { u32(n.num) } else { u }
}

// keep_cap records the room before a child is taken out, so the next add reuses it.
@[inline]
fn (mut n Node) keep_cap() {
	n.num = u64(n.cap())
}

// room makes space for w more entries at the end of container c's run: there already,
// by growing kids when the run ends where kids does, else by moving the run to the end
// of kids with twice its room. Its node's off and num are updated; nothing else moves.
fn (mut d Doc) room(c u32, w u32) {
	mut n := unsafe { &Node(d.nodes.data) + c }
	used := n.used()
	cap := n.cap()
	if used + w <= cap {
		return
	}
	if n.off + cap == u32(d.kids.len) {
		unsafe { d.kids.grow_len(int(w)) } // cold: kids grows to the largest document, then stays
		n.num = u64(cap + w)
		return
	}
	ncap := if cap < 2 { u32(4) } else { 2 * cap }
	off := u32(d.kids.len)
	unsafe {
		d.kids.grow_len(int(ncap)) // cold: as above
		vmemcpy(&u32(d.kids.data) + off, &u32(d.kids.data) + n.off, int(used) * 4)
	}
	n.off = off
	n.num = u64(ncap)
}
