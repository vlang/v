const sizeof_factor = 2

fn getsize[P]() u32 {
	return sizeof(P)
}

fn accept_usize(value uint) uint {
	return value
}

fn test_sizeof_2() {
	assert getsize[f64]() == 8
	$if new_int ?&& x64 {
		assert 8 == getsize[int]()
	} $else {
		assert 4 == getsize[int]()
	}
}

fn test_sizeof_arithmetic_with_untyped_const() {
	assert accept_usize(sizeof_factor * sizeof(voidptr)) == 2 * sizeof(voidptr)
}

// `sizeof` of a local or parameter named `byte` measures the variable's type.
struct Pair {
	a u8
	b u64
}

fn param_width(byte u16) uint {
	return sizeof(byte)
}

fn test_sizeof_byte_local_and_param_use_their_types() {
	byte := Pair{}
	assert sizeof(byte) == sizeof(Pair)
	assert byte.a == 0
	assert param_width(1) == 2
}

struct SizeofStage {
mut:
	a [10]i32
	b f32
}

fn fill_sizeof_stage(mut s SizeofStage) {
	s.b = 2.5
}

fn keep_sizeof_stage(s &SizeofStage) f32 {
	return s.b
}

fn test_sizeof_of_a_local_whose_address_is_taken() {
	mut stage := SizeofStage{}
	fill_sizeof_stage(mut stage)
	assert keep_sizeof_stage(&stage) == 2.5
	assert sizeof(stage) == sizeof(SizeofStage)
	assert sizeof(stage) == 44
	mut n := 7
	p := &n
	assert sizeof(n) == sizeof(int)
	assert unsafe { *p } == 7
}

struct SizeRecord {
mut:
	id     u32
	values [1024]u32
}

type SizeRecordAlias = SizeRecord

fn update_size_record(mut record SizeRecord) {
	record.id = 7
}

fn update_size_record_alias(mut record SizeRecordAlias) {
	record.id = 8
}

fn test_sizeof_heap_promoted_struct_value() {
	mut record := SizeRecord{}
	update_size_record(mut record)
	assert record.id == 7
	assert sizeof(record) == sizeof(SizeRecord)
	assert sizeof(record.values) == sizeof([1024]u32)
	mut alias := SizeRecordAlias{}
	update_size_record_alias(mut alias)
	assert alias.id == 8
	assert sizeof(alias) == sizeof(SizeRecordAlias)
}

fn retain_size_value[T](value &T) &T {
	return value
}

fn test_sizeof_heap_promoted_scalar_array_and_pointer_values() {
	mut scalar := u32(42)
	scalar_ref := retain_size_value(&scalar)
	assert *scalar_ref == 42
	assert sizeof(scalar) == sizeof(u32)
	mut values := [u32(1), 2, 3]!
	array_ref := retain_size_value(&values)
	assert (*array_ref)[2] == 3
	assert sizeof(values) == sizeof([3]u32)
	mut pointer := &scalar
	pointer_ref := retain_size_value(&pointer)
	assert *pointer_ref == pointer
	assert sizeof(pointer) == sizeof(&u32)
}

struct Inode {
mut:
	sector_cnt u32
	size32l    u32
	blocks     [15]u32
}

// `sizeof(inode.blocks)` on a pointer receiver used to be emitted as
// `sizeof(inode.blocks)` in C, where `inode` is a pointer, which the C compiler
// rejects: "member reference type 'Inode *' is a pointer; did you mean to use
// '->'". The selector has to follow the step through the pointer.
fn (inode &Inode) block_bytes() u32 {
	return u32(sizeof(inode.blocks))
}

fn (inode &Inode) fits_inline() bool {
	return inode.size32l <= u32(sizeof(inode.blocks))
}

fn value_receiver_block_bytes(inode Inode) u32 {
	return u32(sizeof(inode.blocks))
}

fn test_sizeof_of_a_field_reached_through_a_pointer_receiver() {
	inode := Inode{}
	assert inode.block_bytes() == u32(60)
}

fn test_sizeof_in_a_comparison_through_a_pointer_receiver() {
	mut inode := Inode{}
	inode.size32l = 12
	assert inode.fits_inline()
	inode.size32l = 61
	assert !inode.fits_inline()
}

fn test_sizeof_through_a_value_receiver_still_uses_a_dot() {
	assert value_receiver_block_bytes(Inode{}) == u32(60)
}

// An alias can stand for the pointer. `type Ref = &Inode` records a types.Alias,
// whose C storage is still a pointer, so the alias has to be erased before asking
// -- otherwise a dot is emitted and the C compiler rejects it.
type Ref = &Inode

fn alias_block_bytes(inode Ref) u32 {
	return u32(sizeof(inode.blocks))
}

struct Holder {
mut:
	inode Inode
}

type HolderRef = &Holder

fn alias_chain_bytes(h HolderRef) u32 {
	return u32(sizeof(h.inode))
}

fn test_sizeof_through_a_pointer_alias() {
	mut inode := Inode{}
	assert alias_block_bytes(Ref(&inode)) == u32(60)
}

fn test_sizeof_of_a_struct_field_through_a_pointer_alias() {
	mut h := Holder{}
	assert alias_chain_bytes(HolderRef(&h)) == u32(sizeof(Inode))
}
