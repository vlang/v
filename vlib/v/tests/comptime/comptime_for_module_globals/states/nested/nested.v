@[has_globals]
module nested

pub struct NestedState {
pub mut:
	g int = 4
}

pub __global nested_state = NestedState{}

pub fn own_field_names() []string {
	mut names := []string{}
	$for field in nested.nested_state.fields {
		names << field.name
	}
	return names
}
