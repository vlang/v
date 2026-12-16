import compress.gzip

@[flag]
enum Perm {
	read
	write
	exec
}

type PermAlias = Perm

type PermAlias2 = PermAlias

type GzipFlags = gzip.DecompressFlags

struct Holder {
mut:
	perm PermAlias
}

fn can_write(p PermAlias) bool {
	return p.has(.write)
}

fn add_exec(mut p PermAlias) {
	p.set(.exec)
}

fn test_an_alias_of_a_flag_enum_has_its_methods() {
	assert can_write(.read | .write)
	assert !can_write(.read)
	mut p := PermAlias(Perm.read)
	assert p.has(.read) && !p.has(.write)
	p.set(.write)
	assert p.all(.read | .write)
	p.clear(.read)
	assert !p.has(.read)
	p.toggle(.exec)
	assert p.has(.exec)
	p.clear_all()
	assert p.is_empty()
	p.set_all()
	assert p.all(.read | .write | .exec)
	add_exec(mut p)
	assert p.has(.exec)
	ptr := &p
	assert ptr.has(.write)
}

fn test_an_alias_of_an_alias_of_a_flag_enum_has_its_methods() {
	mut p := PermAlias2(Perm.write)
	p.set(.read)
	assert p.all(.read | .write)
}

fn test_a_field_of_an_alias_of_a_flag_enum_has_its_methods() {
	mut h := Holder{
		perm: .read
	}
	h.perm.set(.write)
	assert h.perm.all(.read | .write)
	h.perm.toggle(.read)
	assert !h.perm.has(.read)
	h.perm.set_all()
	assert h.perm.all(.read | .write | .exec)
	h.perm.clear_all()
	assert h.perm.is_empty()
}

fn test_an_alias_of_a_flag_enum_of_another_module_has_its_methods() {
	mut f := GzipFlags(gzip.DecompressFlags.parse_zlib_header)
	f.set(.compute_adler32)
	assert f.has(.compute_adler32) && !f.has(.has_more_input)
}

fn test_a_pointer_to_a_flag_enum_has_its_methods() {
	mut p := Perm.read
	ptr := &p
	assert ptr.has(.read) && !ptr.has(.write)
}

// A flag enum with a backing type has its `set_all` mask computed in the C generation.
@[flag]
enum Small as u8 {
	a
	b
	c
}

type SmallAlias = Small

struct SmallHolder {
mut:
	small SmallAlias
}

fn set_all_small(mut s SmallAlias) {
	s.set_all()
}

fn change_small(mut s Small) {
	s.set_all()
	s.clear(.b)
	s.toggle(.a)
}

fn test_an_alias_of_a_flag_enum_with_a_backing_type_has_its_methods() {
	mut h := SmallHolder{
		small: .a
	}
	h.small.set_all()
	assert u8(h.small) == 7
	h.small.clear_all()
	assert h.small.is_empty()
	mut s := SmallAlias(Small.a)
	set_all_small(mut s)
	assert s.all(.a | .b | .c)
	s.clear(.c)
	assert u8(s) == 3
}

fn test_a_mut_parameter_of_a_flag_enum_with_a_backing_type_is_changed() {
	mut s := Small.b
	change_small(mut s)
	assert s == .c
	mut p := &s
	p.set_all()
	assert u8(s) == 7
}

fn test_the_methods_of_a_pointer_to_a_flag_enum_change_its_value() {
	mut p := Perm.read
	mut ptr := &p
	ptr.set(.write)
	ptr.toggle(.exec)
	ptr.clear(.read)
	assert p == .write | .exec
	assert ptr.all(.write | .exec) && !ptr.has(.read)
	ptr.set_all()
	assert p.all(.read | .write | .exec)
	ptr.clear_all()
	assert ptr.is_empty()
}

struct PackedSmall {
mut:
	small SmallAlias
	g1    u8 = 9
	g2    u8 = 8
	g3    u8 = 7
}

fn test_a_mut_parameter_of_an_alias_of_a_backed_flag_enum_keeps_the_next_fields() {
	mut h := PackedSmall{
		small: .a
	}
	set_all_small(mut h.small)
	assert u8(h.small) == 7
	assert h.g1 == 9 && h.g2 == 8 && h.g3 == 7
}

// A value of an alias of a 64 bit enum is passed with the C type of the enum, not as an `int`.
enum Huge as u64 {
	a = 1
	b = 0x100000000
}

type HugeAlias = Huge

fn pass_through(h HugeAlias) HugeAlias {
	return h
}

fn test_an_alias_of_a_u64_enum_keeps_its_value() {
	a := pass_through(HugeAlias(Huge.b))
	assert u64(Huge(a)) == 0x100000000
}

// An alias of a pointer to a backed enum is a pointer to the enum's C type in a signature.
type SmallPtr = &Small

fn store_small_c(p SmallPtr) {
	unsafe {
		*p = Small.c
	}
}

fn test_an_alias_of_a_pointer_to_a_backed_enum_keeps_the_next_fields() {
	mut h := PackedSmall{
		small: .a
	}
	store_small_c(&h.small)
	assert h.small == .c
	assert h.g1 == 9 && h.g2 == 8 && h.g3 == 7
}

fn test_the_methods_of_a_flag_enum_change_the_items_of_a_for_mut_loop() {
	mut perms := [Perm.read, Perm.write]
	for mut p in perms {
		p.set(.exec)
	}
	assert perms == [Perm.read | .exec, Perm.write | .exec]
	mut other := Perm.write
	q := &other
	mut first := perms[0]
	mut ptr := &first
	// A pointer argument is read through, like a value.
	ptr.set(q)
	assert first == .read | .write | .exec
	assert ptr.all(.read | .write | .exec) && ptr.has(q)
}
