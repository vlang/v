// vtest vflags: -w

struct SpawnDirectory {
	ids      []int
	children []SpawnDirectory
}

fn test_generics_fn_infer_nested_generic_fn() {
	root := SpawnDirectory{
		ids:      [7]
		children: [SpawnDirectory{ ids: [11] }]
	}
	mut spawns := []ItemSpawn{}
	load_item_spawns(root, mut spawns)
	assert spawns == [ItemSpawn{ id: 7 }, ItemSpawn{ id: 11 }]
}

fn load_item_spawns(dir SpawnDirectory, mut spawns []ItemSpawn) {
	walk[ItemSpawn](dir, mut spawns)
}

fn append_spawn[T](id int, mut array []T) {
	array << T{ id: id }
}

fn walk[T](dir SpawnDirectory, mut array []T) {
	for id in dir.ids {
		append_spawn(id, mut array)
	}
	for child in dir.children {
		walk(child, mut array)
	}
}

struct ItemSpawn {
	id     int
	amount int = 1
	x      int
	y      int
}
