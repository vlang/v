import os

fn test_dir_removes_every_separator_before_the_last_element() {
	assert os.dir('a//b') == 'a'
	assert os.dir('/a//b') == '/a'
	assert os.dir('a/b///c') == 'a/b'
	assert os.dir('a\\\\b') == 'a'
}

fn test_dir_returns_one_separator_for_the_root() {
	assert os.dir('//a') == '/'
	assert os.dir('///a') == '/'
	assert os.dir('\\\\\\a') == '\\'
}

fn test_dir_keeps_its_other_results() {
	assert os.dir('') == '.'
	assert os.dir('a') == '.'
	assert os.dir('/a') == '/'
	assert os.dir('a/b') == 'a'
	assert os.dir('a/b/') == 'a/b'
	assert os.dir('/usr/lib/test.so') == '/usr/lib'
}
