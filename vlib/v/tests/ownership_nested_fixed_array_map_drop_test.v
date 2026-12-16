// vtest vflags: -d ownership -gc none

struct Stub {
mut:
	data [2][2]map[string]string
}

fn test_assigning_nested_fixed_array_of_maps_drops_nothing() {
	mut stub := Stub{}
	stub.data[1] = [2]map[string]string{}
	mut data := stub.data[1]
	data[0]['key'] = 'value'
	assert data[0]['key'] == 'value'
}
