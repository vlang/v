import a
import b

// Importing a module whose sized enum shares a name with another module's plain
// enum must not give the plain enum the sized enum's backing type: `a.Ev.kind`
// would become a `u8`-sized `b.Kind` and shift every field after it.
fn test_namesake_sized_enum_does_not_change_struct_field_layout() {
	_ := b.Kind.x
	assert sizeof(a.Ev) == 8
	assert __offsetof(a.Ev, code) == 4
}
