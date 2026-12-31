struct TreeFile {
	name string
	size int
}

struct TreeDirectory {
	name string
mut:
	left  PrintTree
	right PrintTree
}

type PrintTree = &TreeDirectory | TreeFile

fn test_recursive_sumtype_stringifies_distinct_payloads() {
	mut tree := PrintTree(TreeFile{'leaf.txt', 220})
	for i in 0 .. 8 {
		tree = &TreeDirectory{'level${i}', TreeFile{'file${i}.txt', i}, tree}
	}
	text := tree.str()
	assert !text.contains('<circular>'), text
	assert !text.contains('unknown sum type value'), text
	assert text.contains("name: 'leaf.txt'"), text
	assert text.contains('size: 220'), text
	for i in 0 .. 8 {
		assert text.contains("name: 'level${i}'"), text
		assert text.contains("name: 'file${i}.txt'"), text
	}
	assert '${tree}' == text
	directory := &TreeDirectory{'root', tree, tree}
	directory_text := directory.str()
	assert !directory_text.contains('<circular>'), directory_text
	assert directory_text.count("name: 'leaf.txt'") == 2, directory_text
}

fn test_recursive_sumtype_shared_payload_is_not_circular() {
	leaf := PrintTree(&TreeDirectory{'shared', TreeFile{'left', 1}, TreeFile{'right', 2}})
	tree := PrintTree(&TreeDirectory{'root', leaf, leaf})
	text := tree.str()
	assert !text.contains('<circular>'), text
	assert text.count("name: 'shared'") == 2, text
}

fn test_recursive_sumtype_actual_cycle_stops() {
	mut tree := PrintTree(&TreeDirectory{'cycle', TreeFile{'left', 1}, TreeFile{'right', 2}})
	back_reference := tree
	match mut tree {
		&TreeDirectory { tree.right = back_reference }
		TreeFile {}
	}
	text := tree.str()
	assert text.contains('<circular>'), text
	assert text.len < 1000, text
	assert text.contains("name: 'left'"), text
}

type Item = []Item | int

fn (item Item) str() string {
	return match item {
		int { item.str() }
		[]Item { '[' + item.map(it.str()).join(',') + ']' }
	}
}

fn test_sumtype_array_map_string() {
	item := Item([Item(1), Item([Item(2), Item(3)])])
	assert item.str() == '[1,[2,3]]'
	match item {
		[]Item {
			assert item.map('x').join(',') == 'x,x'
			assert item.map(fn (value Item) string { return value.str() }).join(';') == '1;[2,3]'
		}
		else {
			assert false
		}
	}
}

type SumList = int | []SumList

fn test_recursive_sumtype_array_distinct_elements() {
	leaf := SumList([SumList(1), SumList(2)])
	assert leaf.str() == 'SumList([SumList(1), SumList(2)])'
	tree := SumList([leaf, leaf])
	assert '${tree}' == 'SumList([${leaf}, ${leaf}])'
}

fn test_recursive_sumtype_array_cycle() {
	mut items := [SumList(1), SumList(2)]
	items[1] = SumList(items[..])
	tree := SumList(items)
	assert tree.str().contains('<circular>')
}
