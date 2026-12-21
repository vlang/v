import lib

// https://github.com/vlang/v/issues/34962
// The boxed generic instance is `lib.Bound[main.Ban]`, while the interface
// dispatch table spells the main type argument bare. The `_typ` of the boxed
// interface literal must still be found, or the first interface call panics.
struct Ban {}

fn test_generic_box_of_main_type_named_like_lib_type() {
	mut r := lib.Registry{}
	r.add(Ban{})
	assert r.all[0].invoke() == 'invoked'
}
