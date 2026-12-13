module fastc

import v.flat
import v.pref

fn test_fastc_tagged_c_array_element_types() {
	assert flat.source_type_name(fastc_array_element_type(flat.source_type_id('Array_struct_iovec')) or { u32(0) }) == 'struct iovec'
	assert flat.source_type_name(fastc_array_element_type(flat.source_type_id('Array_struct_iovec_ptr')) or { u32(0) }) == 'struct iovec*'
	assert flat.source_type_name(fastc_fixed_array_element_type(flat.source_type_id(fastc_fixed_array_type('2', 'struct iovec'))) or { u32(0) }) == 'struct iovec'
}

fn test_fastc_pointer_type_sizeof_and_empty_array_use_c_type_syntax() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate('module main
struct CachedName { value int }
struct array { len int }
fn consume(size int) {}
fn main() {
	ar := array{}
	size := int(sizeof(&CachedName))
	consume(int(3) * int(sizeof(&CachedName)))
	assert sizeof(&CachedName) == sizeof(voidptr)
	println(1 + sizeof(&CachedName))
	println(ar.len)
	println(size)
}
', 'pointer_sizeof_empty_array.v', prefs) or { panic(err) }
	assert c_source.contains('(array){0}'), c_source
	assert !c_source.contains('((array)0)'), c_source
	assert c_source.contains('sizeof(CachedName*)'), c_source
	assert !c_source.contains('sizeof(&CachedName)'), c_source
}
