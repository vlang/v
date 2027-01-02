@[has_globals]
module main

struct GlobalState {
	n int
}

__global state = GlobalState{}

fn test_comptime_for_over_global() {
	mut names := []string{}
	$for field in state.fields {
		names << field.name
	}
	assert names == ['n']
}

fn test_comptime_for_over_global_qualified_with_its_own_module() {
	mut names := []string{}
	$for field in main.state.fields {
		names << field.name
	}
	assert names == ['n']
}

struct PromotedInner {
	n int
}

struct PromotedBase {
	promoted PromotedInner
}

struct PromotedOuter {
	PromotedBase
}

fn test_comptime_for_over_promoted_field() {
	outer := PromotedOuter{}
	mut names := []string{}
	$for field in outer.promoted.fields {
		names << field.name
	}
	assert names == ['n']
}
