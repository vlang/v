// A global of type `?&T` in a nested module, for
// interface_option_box_module_global_read_test.v.
module deep

@[heap]
pub struct DeepConc {
pub mut:
	name string
}

pub __global g_deep = ?&DeepConc(none)
