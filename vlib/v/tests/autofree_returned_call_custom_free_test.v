// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global returned_resource_frees int

struct ReturnedResource {
	id int
}

// Record destruction without releasing memory; this type deliberately has no clone().
@[unsafe]
fn (mut value ReturnedResource) free() {
	unsafe {
		returned_resource_frees += value.id
	}
}

fn query_returned_resource(id int) ?ReturnedResource {
	if id < 0 {
		return none
	}
	return ReturnedResource{ id: id }
}

fn choose_returned_resource(query string, value ReturnedResource) ReturnedResource {
	if query == 'NEW' {
		return ReturnedResource{ id: 2 }
	}
	return value
}

fn forward_direct_resource(query string, id int) ReturnedResource {
	value := ReturnedResource{ id: id }
	return choose_returned_resource(query, value)
}

fn forward_optional_resource(query string, id int) ReturnedResource {
	value := query_returned_resource(id) or { return ReturnedResource{} }
	return choose_returned_resource(query, value)
}

fn use_direct_returned_resource() {
	value := forward_direct_resource('KEEP', 1)
	assert value.id == 1
	assert unsafe { returned_resource_frees } == 0
}

fn use_optional_returned_resource() {
	value := forward_optional_resource('KEEP', 1)
	assert value.id == 1
	assert unsafe { returned_resource_frees } == 0
}

fn test_autofree_transfers_direct_local_returned_by_call() {
	unsafe { returned_resource_frees = 0 }
	use_direct_returned_resource()
	assert unsafe { returned_resource_frees } == 1
}

fn test_autofree_transfers_optional_local_returned_by_call() {
	unsafe { returned_resource_frees = 0 }
	use_optional_returned_resource()
	assert unsafe { returned_resource_frees } == 1
}
