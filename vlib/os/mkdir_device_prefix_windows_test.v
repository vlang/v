import os

// root is spelled with the drive, so that `\\?\` can be put before it.
const root = os.join_path(os.real_path(os.vtmp_dir()), 'mkdir_device_prefix_${os.getpid()}')

// share_host is another name for this computer. `\\127.0.0.1\C$\dir` is `C:\dir`, reached
// through the share that Windows keeps for each drive.
const share_host = '127.0.0.1'

const long_name = 'L'.repeat(245)

// Place is one spelling of the folder that a test makes its folders in.
struct Place {
	start string // what stands before the name of the new folder
	exact bool   // whether Windows takes the name after this prefix as it is
}

// NameCase is the last part of a path, and the folder that it makes.
struct NameCase {
	written string
	exact   string // after a prefix that Windows takes as it is
	tidied  string // after a prefix where Windows drops a dot at the end
}

const name_cases = [
	NameCase{'plain', 'plain', 'plain'},
	NameCase{'dot.', 'dot.', 'dot'},
	NameCase{'space ', 'space ', ''},
	NameCase{'separator\\', 'separator', 'separator'},
	NameCase{'slash/', 'slash', 'slash'},
	NameCase{long_name, long_name, long_name},
]

fn testsuite_begin() {
	assert root[1] == `:`, root
	os.mkdir(root)!
}

fn testsuite_end() {
	os.chdir(os.vtmp_dir())!
	// Only the prefix reaches names such as `dot.`.
	os.rmdir_all('\\\\?\\${root}')!
}

// new_folder makes an empty folder in `root`.
fn new_folder(name string) !string {
	folder := os.join_path(root, name)
	os.mkdir(folder)!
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

// check_every_name runs `make` for every name in every place, each in a folder of its own, and
// expects the named folder there and no other. `space` is what `\\.\` makes of a name that ends
// in a space.
fn check_every_name(label string, space string, make fn (string) !) ! {
	mut wrong := []string{}
	for place_index in 0 .. places(root).len {
		for name_index, name in name_cases {
			folder := new_folder('${label}_${place_index}_${name_index}')!
			place := places(folder)[place_index]
			if name.written == long_name && !place.exact {
				// Windows takes over 260 characters here only where long paths are on.
				continue
			}
			path := place.start + name.written
			expected := if place.exact {
				name.exact
			} else if name.written == 'space ' {
				space
			} else {
				name.tidied
			}
			make(path) or { wrong << '${path}: ${err}' }
			made := os.ls('\\\\?\\${folder}')!
			if made != [expected] {
				wrong << '${path} made ${made}'
			}
		}
	}
	assert wrong == []
}

fn test_mkdir_makes_the_named_folder() {
	assert root.len + long_name.len > 260
	check_every_name('mkdir', 'space', fn (path string) ! {
		os.mkdir(path)!
	})!
}

fn test_mkdir_all_makes_the_named_folder() {
	// mkdir_all ends every name with a separator, and Windows keeps a space that stands before one.
	// It is the same for a path without a prefix.
	check_every_name('mkdir_all', 'space ', fn (path string) ! {
		os.mkdir_all(path)!
		// It is there now, which is no error for mkdir_all.
		os.mkdir_all(path)!
	})!
}

// Every folder on the way is missing, and keeps its own dot.
fn test_mkdir_all_makes_the_missing_parents() {
	folder := new_folder('parents')!
	for index, place in places(folder) {
		first := if place.exact { 'p${index}.' } else { 'p${index}' }
		os.mkdir_all('${place.start}p${index}.\\\\q\\r')!
		assert os.is_dir('\\\\?\\${folder}\\${first}\\q\\r'), place.start
	}
	assert os.ls('\\\\?\\${folder}')!.len == places(folder).len
}

// Every separator after the first two is doubled, and the parent of `a` is missing.
fn test_mkdir_all_reads_several_separators_as_one() {
	folder := new_folder('doubled')!
	for index, place in places(folder) {
		separator := place.start[..1]
		start := place.start[..2] + place.start[2..].replace(separator, separator.repeat(2))
		for _ in 0 .. 2 {
			os.mkdir_all('${start}p${index}${separator.repeat(3)}a${separator.repeat(2)}')!
		}
		assert os.is_dir(os.join_path(folder, 'p${index}', 'a')), start
		// The folder that is there already, and the root alone, are no error.
		os.mkdir_all(start)!
	}
	assert os.ls(folder)!.len == places(folder).len
	os.mkdir_all('\\\\?\\\\${root[..2]}\\\\')!
}

// Windows does not tidy what follows `\\?\`, and mkdir doesn't either.
fn test_mkdir_refuses_dots_and_doubled_separators_after_the_exact_prefix() {
	folder := new_folder('untidy')!
	os.mkdir(os.join_path(folder, 'there'))!
	for tail in ['there\\..\\a', '\\a', 'there\\\\a', 'a\\\\'] {
		mut code := 0
		os.mkdir('\\\\?\\${folder}\\${tail}') or { code = err.code() }
		assert code == 123, tail // ERROR_INVALID_NAME
	}
	assert os.ls(folder)! == ['there']
	assert os.ls(os.join_path(folder, 'there'))! == []
}

// Without a prefix the error names the full path, also when mkdir got a relative one.
fn test_the_error_names_the_full_path_without_a_prefix() {
	folder := new_folder('message')!
	os.chdir(folder)!
	mut message := ''
	os.mkdir('missing\\a') or { message = err.msg() }
	assert message.contains('"${folder}\\missing\\a"'), message
}

fn test_mkdir_all_passes_the_error_code_on() {
	folder := new_folder('code')!
	for place in places(folder) {
		mut code := 0
		os.mkdir_all('${place.start}bad*\\a') or { code = err.code() }
		assert code == 123, place.start // ERROR_INVALID_NAME
	}
	assert os.ls(folder)! == []
}

// Without a prefix `NUL` is a device in every folder, so there is nothing to make.
fn test_a_device_name_is_a_folder_name_after_a_prefix() {
	for index, prefix in ['\\\\?\\', '\\\\.\\'] {
		folder := new_folder('device_${index}')!
		os.mkdir('${prefix}${folder}\\NUL')!
		assert os.ls('\\\\?\\${folder}')! == ['NUL'], prefix
	}
}

// Where long paths are on, over 260 characters work without the prefix too. This path is also
// longer than the buffer that real_path has.
fn test_a_path_over_4096_characters() {
	mut path := '\\\\?\\' + new_folder('deep')!
	for path.len <= 4400 {
		path += '\\' + 'D'.repeat(200)
		os.mkdir(path) or {
			assert false, 'length ${path.len}: ${err.code()}'
			return
		}
	}
	assert os.is_dir(path)
	os.mkdir_all('${path}\\a\\b')!
	assert os.is_dir('${path}\\a\\b')
}

fn test_an_existing_folder_is_an_error_for_mkdir() {
	folder := new_folder('existing')!
	for place in places(folder) {
		mut code := 0
		os.mkdir(place.start) or { code = err.code() }
		assert code == 183, place.start // ERROR_ALREADY_EXISTS
	}
}

fn test_a_file_in_the_way_is_an_error() {
	folder := new_folder('file')!
	os.write_file(os.join_path(folder, 'f'), '')!
	for place in places(folder) {
		for tail in ['f', 'f\\a'] {
			mut failed := false
			os.mkdir_all(place.start + tail) or { failed = true }
			assert failed, place.start + tail
		}
	}
	assert os.ls(folder)! == ['f']
}

// What follows the prefix is no drive, share or volume here, so there is no folder to make. It
// must not become a folder in the current directory.
fn test_a_prefix_without_a_root_makes_nothing() {
	folder := new_folder('no_root')!
	os.chdir(folder)!
	for path in ['\\\\?\\stray', '\\\\.\\stray', '//?/stray', '\\\\?\\stray\\a', '\\\\?\\', '\\\\.\\',
		'\\\\?\\UNC', '\\\\?\\UNC\\', '\\\\?\\unc\\${share_host}', '\\\\.\\UNC\\${share_host}',
		'\\\\?\\UNC\\${share_host}\\v_no_share_${os.getpid()}\\a'] {
		for make in [fn (p string) ! {
			os.mkdir(p)!
		}, fn (p string) ! {
			os.mkdir_all(p)!
		}] {
			mut failed := false
			make(path) or { failed = true }
			assert failed, path
			assert os.ls(folder)! == [], path
		}
	}
}

// Windows reports success for a device that holds no folders, such as `NUL`, and makes nothing.
// Which devices do so depends on the computer and on the account. A folder that is not there
// afterwards is an error.
fn test_a_success_that_made_no_folder_is_an_error() {
	folder := new_folder('no_folder')!
	os.chdir(folder)!
	nul_paths := ['\\\\?\\NUL', '\\\\.\\NUL', '//?/NUL', '\\\\?\\nul\\', '\\\\?\\NUL\\a']
	// `\\?\PIPE\` is a directory, the one that holds the named pipes, so mkdir_all has nothing to
	// make there.
	mut mkdir_paths := nul_paths.clone()
	mkdir_paths << ['\\\\?\\PIPE', '\\\\.\\CONIN$']
	for path in mkdir_paths {
		mut code := 0
		os.mkdir(path) or { code = err.code() }
		assert code == 123, path
		assert os.ls(folder)! == [], path
	}
	for path in nul_paths {
		mut code := 0
		os.mkdir_all(path) or { code = err.code() }
		assert code == 123, path
		assert !os.exists(path), path
		assert os.ls(folder)! == [], path
	}
}

// In a folder that an account may add to and not list, the look at the new folder is refused.
// That says nothing about the folder, which is there.
fn test_a_new_folder_that_can_not_be_looked_at_is_no_error() {
	folder := new_folder('unseen')!
	// `*S-1-1-0` is everyone: no listing of `folder`, and no reading of the attributes of what
	// is put into it.
	for rule in ['*S-1-1-0:(RD)', '*S-1-1-0:(OI)(CI)(IO)(RA)'] {
		assert os.exec(['icacls', folder, '/deny', rule]).exit_code == 0, rule
	}
	made := '\\\\?\\${folder}\\made'
	made_all := '\\\\?\\${folder}\\made_all'
	mut errors := []string{}
	os.mkdir(made) or { errors << 'mkdir: ${err}' }
	refused := !os.is_dir(made)
	os.mkdir_all(made_all) or { errors << 'mkdir_all: ${err}' }
	// The rules go before the checks, so that the folder can be removed after a failure too.
	assert os.exec(['icacls', folder, '/remove:d', '*S-1-1-0', '/T']).exit_code == 0
	assert errors == []
	if !refused {
		eprintln('the look at `${made}` was not refused, so only the plain case was tested')
	}
	mut names := os.ls(folder)!
	names.sort()
	assert names == ['made', 'made_all']
}

// Without a prefix mkdir does not look: `NUL` is a device in every folder, Windows reports success
// for it, and so does mkdir.
fn test_a_device_name_without_a_prefix_is_not_looked_at() {
	folder := new_folder('plain_device')!
	os.chdir(folder)!
	os.mkdir('NUL')!
	os.mkdir(os.join_path(folder, 'NUL'))!
	assert os.ls(folder)! == []
}
