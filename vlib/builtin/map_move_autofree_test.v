// vtest vflags: -autofree -gc none
module builtin

fn test_map_move_transfers_storage_under_autofree() {
	$if v3_backend ? {
		mut original := {
			'one': 1
			'two': 2
		}
		storage := original.data
		mut moved := original.move()
		assert moved.data == storage
		assert original.data != storage
		assert original.len == 0
		assert moved.len == 2
		assert moved['one'] == 1
		assert moved['two'] == 2

		original['new'] = 3
		assert original.len == 1
		assert 'new' !in moved
		assert 'one' !in original

		again := moved.move()
		assert again.data == storage
		assert moved.data != storage
		assert moved.len == 0
		assert again['one'] == 1
		moved['other'] = 4
		assert 'other' !in again
		assert again.len == 2
	}
}

fn test_empty_map_move_keeps_source_reusable_under_autofree() {
	$if v3_backend ? {
		mut original := map[u64]int{}
		storage := original.data
		moved := original.move()
		assert moved.data == storage
		assert moved.len == 0
		assert original.len == 0
		original[u64(1) << 40] = 7
		assert original[u64(1) << 40] == 7
		assert moved.len == 0
	}
}
