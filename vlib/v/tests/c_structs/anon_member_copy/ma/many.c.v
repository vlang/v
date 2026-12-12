module ma

// Members that the header lacks compile as long as only in-place accesses use the C
// struct's other members: `m12` must not make `m1` used, nor `arr` its fixed-array type.
@[typedef]
pub struct C.ma_many {
pub mut:
	m1  struct {
	pub mut:
		a i32
	}
	m2  struct {
	pub mut:
		a i32
	}
	m3  struct {
	pub mut:
		a i32
	}
	m4  struct {
	pub mut:
		a i32
	}
	m5  struct {
	pub mut:
		a i32
	}
	m6  struct {
	pub mut:
		a i32
	}
	m7  struct {
	pub mut:
		a i32
	}
	m8  struct {
	pub mut:
		a i32
	}
	m9  struct {
	pub mut:
		a i32
	}
	m10 struct {
	pub mut:
		a i32
	}
	m11 struct {
	pub mut:
		a i32
	}
	m12 struct {
	pub mut:
		a i32
	}
	arr [4]struct {
	pub mut:
		z i32
	}
	ptr &struct {
	pub mut:
		w i32
	}
}

// many_m12 copies the 12th member out of a C struct.
pub fn many_m12(a i32) i32 {
	mut many := C.ma_many{}
	many.m12.a = a
	m12 := many.m12
	return m12.a
}
