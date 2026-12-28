module fs

fn test_clean_path() {
	assert clean_path('/a//b/./c') == 'a/b/c'
	assert clean_path('a/b/../c') == 'a/c'
	assert clean_path('../../a') == 'a'
	assert clean_path('') == ''
}

fn test_memory_read_write_exists() {
	mut m := new_memory()
	assert !m.exists('a.txt')
	m.write_text('a.txt', 'hello')!
	assert m.exists('a.txt')
	assert m.read('a.txt')! == 'hello'.bytes()
	m.remove('a.txt')!
	assert !m.exists('a.txt')
}

fn test_memory_list_is_immediate_and_sorted() {
	mut m := new_memory()
	m.write_text('src/b.v', 'b')!
	m.write_text('src/a.v', 'a')!
	m.write_text('src/nested/c.v', 'c')!
	assert m.list('src') == ['a.v', 'b.v', 'nested']
	assert m.list('') == ['src']
}

fn test_memory_entries_sorted() {
	mut m := new_memory()
	m.write_text('b.txt', 'b')!
	m.write_text('a/nested.txt', 'a')!
	entries := m.entries()
	assert entries.len == 2
	assert entries[0].path == 'a/nested.txt'
	assert entries[1].path == 'b.txt'
	assert entries[1].data == 'b'.bytes()
}

fn test_memory_remove_dir_all() {
	mut m := new_memory()
	m.write_text('root/a.txt', 'a')!
	m.write_text('root/nested/b.txt', 'b')!
	m.write_text('other.txt', 'o')!
	m.remove_dir_all('root')!
	assert !m.exists('root/a.txt')
	assert !m.exists('root/nested/b.txt')
	assert m.exists('other.txt')
}
