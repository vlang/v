import time { Time }

fn kind[T](x T) string {
	$if T is map[string]Time {
		return 'map of Time'
	} $else $if T is []Time {
		return 'array of Time'
	} $else $if T is Time {
		return 'Time'
	} $else {
		return 'other: ${T.name}'
	}
}

fn test_comptime_type_check_against_selectively_imported_type() {
	assert kind(Time{}) == 'Time'
	assert kind([Time{}]) == 'array of Time'
	assert kind({
		'a': Time{}
	}) == 'map of Time'
	assert kind(1) == 'other: int'
}
