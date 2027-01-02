@[has_globals]
module states

pub struct State {
pub mut:
	f int = 3
}

pub fn (s State) hi() int {
	return s.f
}

pub struct Owner {
pub mut:
	s State
}

pub __global module_state = State{}
pub __global module_owner = Owner{}

pub fn own_field_names() []string {
	mut names := []string{}
	$for field in states.module_state.fields {
		names << field.name
	}
	return names
}
