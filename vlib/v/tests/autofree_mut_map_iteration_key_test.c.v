// vtest vflags: -gc none -autofree -d track_heap -nocache
module main

#include "@VEXEROOT/vlib/v/tests/testdata/autofree_map_key_heap_tracking.h"

fn C.map_key_heap_start()
fn C.map_key_heap_stop() int

fn update_map(mut m map[string]int, mode int) int {
	mut total := 0
	for k, mut v in m {
		v++
		total += k.len
		if mode == 1 {
			continue
		}
		if mode == 2 {
			break
		}
		if mode == 3 {
			return total
		}
	}
	return total
}

fn test_autofree_mutable_map_iteration_releases_cloned_keys() {
	mut m := {
		'abc': 1
		'def': 2
	}
	for mode in 0 .. 4 {
		C.map_key_heap_start()
		total := update_map(mut m, mode)
		live := C.map_key_heap_stop()
		assert live == 0, 'mode ${mode}'
		assert total == if mode < 2 { 6 } else { 3 }
	}
	assert m['abc'] + m['def'] == 9
	for _, mut v in m {
		v++
	}
	assert m['abc'] + m['def'] == 11
}
