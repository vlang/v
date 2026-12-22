import a
import b

// https://github.com/vlang/v/issues/34708
// `a.Kind` and `b.Kind` share a short name but have different sizes. The
// short-name fallback of the enum backing lookup must not give `a.Kind` the
// `u8` backing of `b.Kind`, which would change the layout of `a.Ev`.
fn test_same_named_sized_enum_field_keeps_owner_layout() {
	_ := b.Kind.x
	assert sizeof(a.Ev) == 8
	assert __offsetof(a.Ev, code) == 4
}
