// Module globals of type `?&T` for interface_option_box_module_global_read_test.v.
// Each is boxed into `?Interface` by the test, which also imports this module under an
// alias, so each global has its own concrete type.
module interface_box_globals

@[heap]
pub struct PlainConc {
pub mut:
	name string
}

@[heap]
pub struct AliasConc {
pub mut:
	name string
}

pub __global g_plain = ?&PlainConc(none)
pub __global g_alias = ?&AliasConc(none)
