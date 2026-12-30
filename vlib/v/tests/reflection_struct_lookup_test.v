import v.reflection

@[heap]
struct ReflectedPoint {
pub mut:
	x       int
	title   string @[json: 'label']
	details ?string
}

fn test_struct_lookup() {
	typ := reflection.type_of(ReflectedPoint{})
	assert typ.name == 'ReflectedPoint'
	assert typ.idx == typeof[ReflectedPoint]().idx
	assert typ.sym.kind == .struct
	assert typ.sym.mod == 'main'
	info := typ.sym.info as reflection.Struct
	assert info.attrs[0].name == 'heap'
	assert info.fields.len == 3
	assert info.fields[2].typ.has_flag(.option)
	assert info.fields[0].name == 'x'
	assert info.fields[0].typ.idx() == typeof[int]().idx
	assert info.fields[0].is_pub && info.fields[0].is_mut
	assert info.fields[1].attrs[0].arg == 'label'
}

struct ReflectedWrappedFields {
	count atomic int
	value shared int
}

fn test_struct_wrapped_field_types() {
	typ := reflection.type_of(ReflectedWrappedFields{})
	fields := (typ.sym.info as reflection.Struct).fields
	assert fields[0].typ.idx() == typeof[int]().idx
	assert fields[0].typ.has_flag(.atomic_f)
	assert fields[1].typ.idx() == typeof[int]().idx
	assert fields[1].typ.has_flag(.shared_f)
}
