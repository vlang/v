import os

// root is spelled with the drive, so that `\\?\` can be put before it.
const root = os.join_path(os.real_path(os.vtmp_dir()), 'device_prefix_paths_${os.getpid()}')

// share_host is another name for this computer. `\\127.0.0.1\C$\dir` is `C:\dir`, reached
// through the share that Windows keeps for each drive.
const share_host = '127.0.0.1'

// child_mode is the variable that tells a copy of this program what to do instead of the tests.
const child_mode = 'V_DEVICE_PREFIX_PATHS_CHILD'

// twins are folder names that are one and the same without a `\\?\` prefix. Each of the folders
// holds a file that only it has.
const twins = {
	'twin':  'plain.txt'
	'twin.': 'dot.txt'
	'twin ': 'space.txt'
}

// Place is one spelling of a folder.
struct Place {
	start string // the folder, with a separator at the end
	exact bool   // whether Windows takes the name after this prefix as it is
}

fn testsuite_begin() {
	mode := os.getenv(child_mode)
	if mode == 'list' {
		names := os.ls('.') or { ['${err}'] }
		println('listed ${names}')
		// Each twin has a file of its own, that can be opened in a folder that may not be listed.
		println('holds ${twins.values().filter(os.exists(it))}')
		exit(0)
	} else if mode != '' {
		// The folder to start a process in. Such a start can end this program, and not the tests.
		os.setenv(child_mode, 'list', true)
		mut p := os.new_process(os.executable())
		p.set_work_folder(mode)
		p.wait()
		exit(0)
	}
	assert root[1] == `:`, root
	os.mkdir(root)!
}

fn testsuite_end() {
	// Only the prefix reaches names such as `twin.`.
	os.rmdir_all('\\\\?\\${root}')!
}

// new_folder makes an empty folder in `root`.
fn new_folder(name string) !string {
	folder := os.join_path(root, name)
	os.mkdir(folder)!
	return folder
}

// new_twins makes a folder that holds the three folders of `twins`.
fn new_twins(name string) !string {
	folder := new_folder(name)!
	for twin, file in twins {
		os.mkdir('\\\\?\\${folder}\\${twin}')!
		os.write_file('\\\\?\\${folder}\\${twin}\\${file}', file)!
	}
	return folder
}

// places returns the spellings of `folder` that start with a device prefix. Those that go
// through a share are left out where this account can't use the drive shares.
fn places(folder string) []Place {
	mut all := [
		Place{'\\\\?\\${folder}\\', true},
		Place{'//?/${folder}/'.replace('\\', '/'), true},
		Place{'\\\\.\\${folder}\\', false},
	]
	on_share := '${share_host}\\${folder[..1]}$\\${folder[3..]}\\'
	if !os.is_dir('\\\\${on_share}') {
		eprintln('skipping the share, `\\\\${on_share}` can not be reached')
		return all
	}
	for tag in ['UNC', 'unc'] {
		all << Place{'\\\\?\\${tag}\\${on_share}', true}
		all << Place{'\\\\.\\${tag}\\${on_share}', false}
	}
	return all
}

// listed returns the sorted names in `folder`, which is spelled without a prefix.
fn listed(folder string) ![]string {
	mut names := os.ls('\\\\?\\${folder}')!
	names.sort()
	return names
}

// link makes a symbolic link, and reports whether this account may do so.
fn link(target string, path string) bool {
	os.symlink(target, path) or {
		eprintln('skipping the link `${path}`: ${err}')
		return false
	}
	return true
}

fn test_cp_all_copies_the_named_folder() {
	folder := new_twins('source')!
	for place_index, place in places(folder) {
		for twin, file in twins {
			out := os.join_path(root, 'source_${place_index}_${file}')
			os.cp_all(place.start + twin, out, false)!
			expected := if place.exact { file } else { 'plain.txt' }
			assert listed(out)! == [expected], place.start + twin
		}
	}
}

fn test_cp_all_makes_the_named_folder() {
	source := new_folder('new_destination_source')!
	os.mkdir_all(os.join_path(source, 'a', 'b'))!
	os.write_file(os.join_path(source, 'a', 'b', 'file.txt'), 'text')!
	for place_index in 0 .. places(root).len {
		for name_index, name in ['out', 'out.', 'out '] {
			folder := new_folder('new_destination_${place_index}_${name_index}')!
			place := places(folder)[place_index]
			os.cp_all(source, place.start + name, false)!
			expected := if place.exact { name } else { 'out' }
			assert listed(folder)! == [expected], place.start + name
			assert os.read_file('\\\\?\\${folder}\\${expected}\\a\\b\\file.txt')! == 'text'
		}
	}
}

fn test_cp_all_copies_into_the_named_folder() {
	source := new_folder('old_destination_source')!
	os.write_file(os.join_path(source, 'new.txt'), '')!
	for place_index in 0 .. places(root).len {
		for twin, file in twins {
			folder := new_twins('old_destination_${place_index}_${file}')!
			place := places(folder)[place_index]
			// The folder and the single file take different ways through cp_all.
			os.cp_all(source, place.start + twin, false)!
			os.cp_all(os.join_path(source, 'new.txt'), place.start + twin, true)!
			named := if place.exact { twin } else { 'twin' }
			for other, other_file in twins {
				mut expected := [other_file]
				if other == named {
					expected << 'new.txt'
				}
				expected.sort()
				assert listed('${folder}\\${other}')! == expected, '${place.start}${twin}: ${other}|'
			}
		}
	}
}

fn test_cp_all_keeps_the_names_inside_a_tree() {
	folder := new_twins('tree')!
	os.mkdir('\\\\?\\${folder}\\twin.\\deep ')!
	os.write_file('\\\\?\\${folder}\\twin.\\deep \\deep.', 'deep')!
	out := os.join_path(root, 'tree_out')
	os.cp_all('\\\\?\\${folder}', '\\\\?\\${out}', false)!
	assert listed(out)! == ['twin', 'twin ', 'twin.']
	assert listed('${out}\\twin')! == ['plain.txt']
	assert listed('${out}\\twin ')! == ['space.txt']
	assert listed('${out}\\twin.')! == ['deep ', 'dot.txt']
	assert os.read_file('\\\\?\\${out}\\twin.\\deep \\deep.')! == 'deep'
}

fn test_cp_all_copies_and_replaces_the_named_file() {
	folder := new_folder('files')!
	for name in ['from', 'from.', 'to', 'to.'] {
		os.write_file('\\\\?\\${folder}\\${name}', name)!
	}
	mut refused := false
	os.cp_all('\\\\?\\${folder}\\from.', '\\\\?\\${folder}\\to.', false) or { refused = true }
	assert refused
	os.cp_all('\\\\?\\${folder}\\from.', '\\\\?\\${folder}\\to.', true)!
	os.cp_all('\\\\?\\${folder}\\from.', '\\\\?\\${folder}\\new ', false)!
	assert listed(folder)! == ['from', 'from.', 'new ', 'to', 'to.']
	assert os.read_file('\\\\?\\${folder}\\to')! == 'to'
	assert os.read_file('\\\\?\\${folder}\\to.')! == 'from.'
	assert os.read_file('\\\\?\\${folder}\\new ')! == 'from.'
}

fn test_cp_all_reports_a_missing_source_next_to_its_twin() {
	folder := new_folder('missing')!
	os.mkdir(os.join_path(folder, 'only'))!
	for place in places(folder) {
		if !place.exact {
			continue
		}
		for name in ['only.', 'only '] {
			mut message := ''
			os.cp_all(place.start + name, os.join_path(root, 'missing_out'), false) or {
				message = err.msg()
			}
			assert message == "Source path doesn't exist: ${place.start}${name}"
		}
	}
	assert !os.exists(os.join_path(root, 'missing_out'))
}

// A link is followed, with the prefix and without it.
fn test_cp_all_follows_a_link_to_the_named_target() {
	folder := new_twins('links')!
	os.write_file(os.join_path(folder, 'target.txt'), 'target')!
	long := '\\\\?\\${folder}\\'
	if !link('${long}twin', '${long}to_plain') || !link('${long}twin.', '${long}to_dot')
		|| !link('${long}twin ', '${long}link.') || !link('${long}target.txt', '${long}file_link') {
		return
	}
	for name, expected in {
		'to_plain':  'plain.txt'
		'to_dot':    'dot.txt'
		'link.':     'space.txt'
		'file_link': 'target.txt'
	} {
		out := new_folder('links_${expected}')!
		os.cp_all(long + name, out, false)!
		assert listed(out)! == [expected], name
	}
	// A link as destination stays one, and what it points to changes.
	os.cp_all('${long}twin.\\dot.txt', '${long}file_link', true)!
	assert os.is_link('${long}file_link')
	assert os.read_file('${long}target.txt')! == 'dot.txt'
	os.cp_all('${long}twin.', '${long}to_plain', true)!
	assert os.is_link('${long}to_plain')
	assert listed('${folder}\\twin')! == ['dot.txt', 'plain.txt']
}

fn test_mv_by_cp_moves_the_named_folder() {
	folder := new_twins('move')!
	os.mv_by_cp('\\\\?\\${folder}\\twin.', '\\\\?\\${folder}\\moved.')!
	assert listed(folder)! == ['moved.', 'twin', 'twin ']
	assert listed('${folder}\\moved.')! == ['dot.txt']
}

// What is deleted must be what was copied, however the source is spelled.
fn test_mv_by_cp_deletes_what_it_copied() {
	names := ['file', 'file.', 'file ', 'twin', 'twin.', 'twin ']
	// The share is only tried where the folder can be reached through it.
	spellings := places(new_folder('from')!)
	os.rmdir('${root}\\from')!
	mut count := 0
	for spelling in spellings {
		for start in [spelling.start, '${spelling.start}twin\\..\\', spelling.start + '\\'] {
			for end in ['', '\\'] {
				for name in names {
					if end != '' && name.starts_with('file') {
						continue
					}
					folder := new_twins('from')!
					for file in names[..3] {
						os.write_file('\\\\?\\${folder}\\${file}', file)!
					}
					// Without `\\?\`, a separator keeps a space before it, but not one dot.
					moved := if spelling.exact || name + end == 'twin \\' {
						name
					} else {
						name[..4]
					}
					os.mv_by_cp(start + name + end, '${root}\\to')!
					source := '${start}${name}${end}|'
					assert listed(folder)! == names.filter(it != moved).sorted(), source
					if name.starts_with('file') {
						assert os.read_file('${root}\\to')! == moved, source
						os.rm('${root}\\to')!
					} else {
						assert listed('${root}\\to')! == [twins[moved]], source
						os.rmdir_all('${root}\\to')!
					}
					for twin, file in twins {
						if twin != moved {
							assert listed('${folder}\\${twin}')! == [file], source
						}
					}
					os.rmdir_all('\\\\?\\${folder}')!
					count++
				}
			}
		}
	}
	assert count > 0
}

// The link is deleted, and not the folder that it leads to.
fn test_mv_by_cp_deletes_a_link_and_keeps_its_target() {
	folder := new_twins('move_link')!
	if !link('${folder}\\twin', '${folder}\\link') {
		return
	}
	os.mv_by_cp('//?/${folder}/link'.replace('\\', '/'), '${folder}\\moved')!
	assert listed(folder)! == ['moved', 'twin', 'twin ', 'twin.']
	assert listed('${folder}\\moved')! == ['plain.txt']
	assert listed('${folder}\\twin')! == ['plain.txt']
}

// These paths are longer than the buffer that real_path starts with.
fn test_a_path_over_4096_characters() {
	mut path := '\\\\?\\' + new_folder('deep')!
	for path.len <= 4400 {
		path += '\\' + 'D'.repeat(200)
		os.mkdir(path)!
	}
	os.mkdir('${path}\\twin.')!
	os.write_file('${path}\\twin.\\dot.txt', '')!
	assert os.real_path(path) == path[4..]
	os.cp_all('${path}\\twin.', '${path}\\out.', false)!
	assert os.ls('${path}\\out.')! == ['dot.txt']
	assert !os.exists('${path}\\out')
	// After `\\.\` such a path needs a program with the long path setting, which MSVC builds lack.
	os.write_file('${path}\\plain.txt', '')!
	dotted := '\\\\.\\${path[4..]}\\plain.txt'
	if os.exists(dotted) {
		out := os.join_path(root, 'deep_out')
		os.cp_all(dotted, out, false)!
		assert os.is_file(out)
	}
}

// A name of 4095 characters is the longest that fits in the buffer that real_path starts with.
fn test_paths_around_the_size_of_the_buffer() {
	mut parent := '\\\\?\\' + new_folder('edge')!
	for parent.len < os.max_path_len - 400 {
		parent += '\\' + 'D'.repeat(199)
		os.mkdir(parent)!
	}
	// One more level, so that what is left is a valid name.
	parent += '\\' + 'E'.repeat((os.max_path_len - parent.len) / 2)
	os.mkdir(parent)!
	for size in os.max_path_len - 2 .. os.max_path_len + 3 {
		path := parent + '\\' + 'F'.repeat(size - parent.len - 1)
		assert path.len == size
		os.write_file(path, '${size}')!
		assert os.real_path(path) == path[4..], '${size}'
		out := os.join_path(root, 'edge_${size}')
		os.cp_all(path, out, false)!
		assert os.read_file(out)! == '${size}'
	}
}

// A file that is open for reading can still be opened to look up its name.
fn test_real_path_of_a_file_that_is_open() {
	folder := new_folder('open')!
	target := os.join_path(folder, 'target')
	os.mkdir(target)!
	os.write_file(os.join_path(target, 'file.txt'), 'open')!
	// A junction needs no special right.
	junction := os.join_path(folder, 'junction')
	made := os.exec(['cmd', '/c', 'mklink', '/J', junction, target])
	assert made.exit_code == 0, made.output
	mut file := os.open(os.join_path(target, 'file.txt'))!
	defer { file.close() }
	for start in ['', '\\\\?\\', '\\\\.\\'] {
		assert os.real_path('${start}${junction}\\file.txt') == '${target}\\file.txt', start
	}
}

// A device can be opened, but has no name that could be looked up.
fn test_real_path_of_a_device() {
	for device in ['NUL', '\\\\.\\NUL'] {
		assert os.real_path(device) == device
	}
}

fn test_is_executable_looks_at_the_named_file() {
	folder := new_twins('executable')!
	for file in ['tool.exe', 'twin.\\deep.exe', 'twin.\\deep.txt'] {
		os.write_file('\\\\?\\${folder}\\${file}', '')!
	}
	for place in places(folder) {
		assert os.is_executable(place.start + 'tool.exe'), place.start
		// There is only `tool.exe`, which Windows takes for these names after `\\.\`.
		assert os.is_executable(place.start + 'tool.exe.') == !place.exact, place.start
		assert os.is_executable(place.start + 'tool.exe ') == !place.exact, place.start
		assert os.is_executable(place.start + 'twin.\\deep.exe') == place.exact, place.start
		assert !os.is_executable(place.start + 'twin.\\deep.txt'), place.start
	}
	long := '\\\\?\\${folder}\\'
	if link('${long}twin.\\deep.exe', '${long}link') {
		assert os.is_executable('${long}link')
	}
}

// folder_of_child starts a process in `work_folder`, and returns the names that it finds there.
fn folder_of_child(work_folder string, assign bool) string {
	os.setenv(child_mode, 'list', true)
	defer {
		os.unsetenv(child_mode)
	}
	mut p := os.new_process(os.executable())
	if assign {
		p.work_folder = work_folder
	} else {
		p.set_work_folder(work_folder)
	}
	p.set_redirect_stdio()
	p.wait()
	output := p.stdout_slurp()
	p.close()
	return output.find_between('listed [', ']')
}

fn test_a_process_starts_in_the_named_folder() {
	folder := new_twins('work')!
	os.mkdir('\\\\?\\${folder}\\twin..')!
	os.write_file('\\\\?\\${folder}\\twin..\\dots.txt', '')!
	for place in places(folder) {
		for name, file in {
			'twin':   'plain.txt'
			'twin ':  'space.txt'
			'twin..': 'dots.txt'
		} {
			expected := if place.exact { file } else { 'plain.txt' }
			for assign in [false, true] {
				assert folder_of_child(place.start + name, assign) == "'${expected}'", '${place.start}${name}| ${assign}'
			}
		}
	}
}

// A volume can have no drive letter, and then its folders have no name without a prefix. A folder
// that may not be read, named through its volume, is such a path on every computer.
fn test_a_process_starts_in_a_folder_without_a_drive_letter() {
	folder := new_twins('volume')!
	answer := os.exec(['mountvol', folder[..3], '/L'])
	volume := answer.output.trim_space()
	if answer.exit_code != 0 || !volume.starts_with('\\\\?\\Volume{') {
		eprintln('skipping, ${folder[..3]} has no volume name: ${volume}')
		return
	}
	defer {
		os.unsetenv(child_mode)
	}
	for name in ['twin', 'twin ', 'twin.'] {
		path := '\\\\?\\${folder}\\${name}'
		user := os.getenv('USERDOMAIN') + '\\' + os.getenv('USERNAME')
		denied := os.exec(['icacls', path, '/deny', '${user}:(RD)'])
		assert denied.exit_code == 0, denied.output
		if _ := os.ls(path) {
			eprintln('skipping, `${path}` can be read all the same')
			return
		}
		work_folder := volume + path[7..]
		os.setenv(child_mode, work_folder, true)
		result := os.exec([os.executable()])
		allowed := os.exec(['icacls', path, '/remove:d', user])
		assert allowed.exit_code == 0, allowed.output
		// No spelling reaches `twin.`, see test_a_process_does_not_start_in_another_folder.
		started := name != 'twin.'
		assert result.exit_code == int(!started), '${work_folder}|: ${result.output}'
		assert result.output.contains("holds ['${twins[name]}']") == started, '${work_folder}|: ${result.output}'
	}
}

// A root ends in a separator already, and takes no second one.
fn test_a_process_starts_in_the_root_of_a_drive() {
	path := os.real_path(root)
	assert folder_of_child('\\\\?\\${path[..3]}', false).contains("'${path.split('\\')[1]}'")
}

// After `\\?\` Windows resolves no `.`, `..` or doubled separator. These functions do, and the names
// beside them stay whole.
fn test_dots_and_doubled_separators_after_a_prefix() {
	folder := new_twins('spellings')!
	os.mkdir('\\\\?\\${folder}\\twin.\\sub')!
	source := new_folder('spellings_source')!
	os.write_file(os.join_path(source, 'new.txt'), '')!
	for index, between in ['.\\', '\\', 'twin\\..\\', 'missing\\..\\', 'twin.\\sub\\..\\..\\'] {
		start := '\\\\?\\${folder}\\${between}'
		out := os.join_path(root, 'spellings_${index}')
		os.cp_all('${start}twin.', out, false)!
		assert listed(out)! == ['dot.txt', 'sub'], start
		os.cp_all(source, '${start}out${index}.', false)!
		assert listed('${folder}\\out${index}.')! == ['new.txt'], start
		assert folder_of_child('${start}twin ', false) == "'space.txt'", start
	}
	// A separator at the end still says that a folder is meant.
	mut refused := false
	os.cp_all('\\\\?\\${folder}\\twin\\plain.txt\\', os.join_path(root, 'spellings_file'), false) or {
		refused = true
	}
	assert refused
}

// Windows drops the space of `\\.\...\twin ` itself, but not of `\\.\...\twin \new.txt`. A folder
// that may not be read can't be asked for its name, and the copy must not go to `twin ` then.
fn test_cp_all_into_a_folder_that_may_not_be_read() {
	folder := new_twins('unreadable')!
	source := new_folder('unreadable_source')!
	os.write_file(os.join_path(source, 'new.txt'), '')!
	plain := os.join_path(folder, 'twin')
	everyone := '*S-1-1-0'
	denied := os.exec(['icacls', plain, '/deny', '${everyone}:(RD)'])
	assert denied.exit_code == 0, denied.output
	mut failure := ''
	os.cp_all(source, '\\\\.\\${folder}\\twin ', false) or { failure = err.msg() }
	allowed := os.exec(['icacls', plain, '/remove:d', everyone])
	assert allowed.exit_code == 0, allowed.output
	assert failure == ''
	assert listed(plain)! == ['new.txt', 'plain.txt']
	assert listed('${folder}\\twin ')! == ['space.txt']
}

// cmd.exe goes to the Windows folder when its work folder still has a prefix.
fn test_cmd_starts_in_a_folder_with_a_prefix() {
	folder := new_twins('cmd')!
	mut p := os.new_process(os.join_path(os.getenv('SystemRoot'), 'System32', 'cmd.exe'))
	p.set_args(['/d', '/c', 'dir', '/b'])
	p.set_work_folder('\\\\?\\${folder}\\twin')
	p.set_redirect_stdio()
	p.wait()
	output := p.stdout_slurp()
	p.close()
	assert output.trim_space() == 'plain.txt'
}

// Windows starts no process in a folder whose name ends in one dot, or below one. It takes the
// name without the dot instead, so this must fail as it does for a missing folder.
fn test_a_process_does_not_start_in_another_folder() {
	folder := new_twins('refused')!
	for twin in ['twin', 'twin.'] {
		os.mkdir('\\\\?\\${folder}\\${twin}\\sub')!
	}
	defer {
		os.unsetenv(child_mode)
	}
	for work_folder, refused in {
		'${folder}\\twin':              false
		'\\\\?\\${folder}\\twin':       false
		'${folder}\\missing':           true
		'\\\\?\\${folder}\\missing':    true
		'\\\\?\\${folder}\\twin.':      true
		'\\\\?\\${folder}\\twin.\\sub': true
		'\\\\?\\${folder}\\twin...':    true
	} {
		os.setenv(child_mode, work_folder, true)
		result := os.exec([os.executable()])
		assert result.exit_code == int(refused), '${work_folder}: ${result.output}'
		assert result.output.contains('listed [') == !refused, '${work_folder}: ${result.output}'
		assert result.output.contains('The directory name is invalid') == refused, '${work_folder}: ${result.output}'
	}
}
