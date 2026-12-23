// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global temporary_projection_drops int

struct ProjectionProbe {
	live bool
}

fn (mut probe ProjectionProbe) free() {
	assert probe.live
	unsafe { temporary_projection_drops++ }
}

fn result_projection_probe(ok bool) !ProjectionProbe {
	if !ok { return error('missing probe') }
	return ProjectionProbe{ live: true }
}

fn option_projection_probe(ok bool) ?ProjectionProbe {
	if !ok { return none }
	return ProjectionProbe{ live: true }
}

fn result_projection_live(ok bool) !bool {
	return result_projection_probe(ok)!.live
}

fn option_projection_live(ok bool) ?bool {
	return option_projection_probe(ok)?.live
}

fn test_autofree_drops_unwrapped_temporary_after_field_read() {
	unsafe { temporary_projection_drops = 0 }
	assert result_projection_live(true)!
	assert unsafe { temporary_projection_drops } == 1
	assert option_projection_live(true)?
	assert unsafe { temporary_projection_drops } == 2
}

fn test_autofree_does_not_drop_failed_result_or_absent_option() {
	unsafe { temporary_projection_drops = 0 }
	result_projection_live(false) or {
		assert err.msg() == 'missing probe'
		assert unsafe { temporary_projection_drops } == 0
	}
	option_projection_live(false) or {
		assert unsafe { temporary_projection_drops } == 0
		return
	}
	assert false
}

struct ProjectionName {
	name string
}

fn projection_name(n int) ProjectionName {
	return ProjectionName{ name: 'n'.repeat(n) }
}

fn projection_in_defer(n int, mut seen []bool) string {
	defer {
		seen << projection_name(n).name.len == projection_name(n + 1).name.len
		seen << projection_name(n).name == projection_name(n).name
	}
	if n == 0 { return 'early' }
	return 'late'
}

fn test_autofree_projection_in_defer_of_value_returning_function() {
	mut seen := []bool{}
	assert projection_in_defer(0, mut seen) == 'early'
	assert projection_in_defer(3, mut seen) == 'late'
	assert seen == [false, true, false, true]
}
