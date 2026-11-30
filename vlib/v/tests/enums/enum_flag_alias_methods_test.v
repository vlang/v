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
