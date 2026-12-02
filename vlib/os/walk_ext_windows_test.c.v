module os

#define v_os_walk_ext_test_handle_count(address, process, count) (((BOOL (WINAPI *)(HANDLE, PDWORD))(address))((process), (count)))

fn C.v_os_walk_ext_test_handle_count(address voidptr, process voidptr, count &C.DWORD) i32

// walk_ext_test_handles is the number of handles this process holds.
fn walk_ext_test_handles() int {
	// The bundled TCC import library omits GetProcessHandleCount, so it is looked up by name,
	// as in walk_windows_test.c.v.
	kernel32 := C.GetModuleHandleA(c'kernel32.dll')
	assert kernel32 != 0
	address := C.GetProcAddress(kernel32, c'GetProcessHandleCount')
	assert address != unsafe { nil }
	mut count := C.DWORD(0)
	assert C.v_os_walk_ext_test_handle_count(address, C.GetCurrentProcess(), &count) != 0
	return int(count)
}

// walk_dir opens every directory it lists, and opens one with nothing in it a second time to
// tell it from one that may not be listed; walk_ext opens every directory it lists. A handle
// that is not closed again stays open for the life of the process, and no result shows it.
fn test_walk_dir_and_walk_ext_close_every_handle_they_open() {
	root := join_path(vtmp_dir(), 'walk_dir_handles_${getpid()}')
	rmdir_all(root) or {}
	for i in 0 .. 50 {
		mkdir_all(join_path_single(root, 'empty_${i}'))!
	}
	mkdir_all(join_path(root, 'full', 'inner'))!
	write_file(join_path(root, 'full', 'inner', 'file.txt'), 'x')!
	defer {
		rmdir_all(root) or {}
	}
	nothing := fn (path string, entry WalkDirEntry) WalkDirAction {
		return .proceed
	}
	// One walk of each first, so that whatever the first use of anything opens is open already.
	walk_dir(root, nothing)!
	walk_ext(root, '')
	before := walk_ext_test_handles()
	rounds := 20
	for _ in 0 .. rounds {
		walk_dir(root, nothing)!
		walk_ext(root, '')
	}
	// 50 empty folders are opened a second time per walk_dir: 1000 handles would stay open if
	// those were not closed, and more if the folders listed were not.
	grown := walk_ext_test_handles() - before
	assert grown < rounds, 'the process holds ${grown} more handles after ${2 * rounds} walks'
}

// walk_ext_test_tree makes a folder for the tests of walk_ext and walk_dir on Windows:
//   .dot.txt  .hidden\in_hidden.txt  deep\deeper\z.md  empty\  file.txt  sub\in_sub.txt
//   link -> sub and deep\jump -> sub (junctions)
// The caller removes it with walk_ext_test_tree_remove.
fn walk_ext_test_tree(name string) !string {
	walk_ext_test_sweep(name)
	folder := join_path(vtmp_dir(), '${name}_${getpid()}')
	walk_ext_test_tree_remove(folder)
	mkdir_all(join_path_single(folder, 'sub'))!
	mkdir_all(join_path(folder, 'deep', 'deeper'))!
	mkdir_all(join_path_single(folder, '.hidden'))!
	mkdir_all(join_path_single(folder, 'empty'))!
	write_file(join_path(folder, 'sub', 'in_sub.txt'), 'x')!
	write_file(join_path(folder, 'deep', 'deeper', 'z.md'), 'x')!
	write_file(join_path(folder, '.hidden', 'in_hidden.txt'), 'x')!
	write_file(join_path_single(folder, 'file.txt'), 'x')!
	write_file(join_path_single(folder, '.dot.txt'), 'x')!
	walk_ext_test_junction(join_path_single(folder, 'link'), join_path_single(folder, 'sub'))
	// One below the root as well: the root is listed by name, a directory below it is not.
	walk_ext_test_junction(join_path(folder, 'deep', 'jump'), join_path_single(folder, 'sub'))
	return folder
}

fn walk_ext_test_junction(link string, target string) {
	made := exec(['cmd', '/c', 'mklink', '/J', link, target])
	assert made.exit_code == 0, made.output
}

fn walk_ext_test_tree_remove(folder string) {
	// The links first, so that removing the folder can not reach through them.
	rmdir(join_path_single(folder, 'link')) or {}
	rmdir(join_path(folder, 'deep', 'jump')) or {}
	rmdir_all(folder) or {}
}

// walk_ext_test_names cuts `prefix` off every path and sorts what is left.
fn walk_ext_test_names(paths []string, prefix string) []string {
	mut names := []string{}
	for path in paths {
		assert path.starts_with(prefix), '${path} does not start with ${prefix}'
		names << path[prefix.len..]
	}
	names.sort()
	return names
}

// What walk_ext returns is written out here once, for the root as an absolute path, so that
// the comparisons with the walk by name below do not rest on that walk alone.
fn test_walk_ext_returns_the_files_below_a_folder() {
	folder := walk_ext_test_tree('walk_ext_files')!
	defer {
		walk_ext_test_tree_remove(folder)
	}
	prefix := folder + '\\'
	// A link is no directory to enter: it is an entry, which has no extension here.
	assert walk_ext_test_names(walk_ext(folder, '.txt'), prefix) == ['file.txt', 'sub\\in_sub.txt']
	assert walk_ext_test_names(walk_ext(folder, '.txt', hidden: true), prefix) == [
		'.dot.txt',
		'.hidden\\in_hidden.txt',
		'file.txt',
		'sub\\in_sub.txt',
	]
	assert walk_ext_test_names(walk_ext(folder, ''), prefix) == ['deep\\deeper\\z.md', 'deep\\jump',
		'file.txt', 'link', 'sub\\in_sub.txt']
	assert walk_ext_test_names(walk_ext(folder, '.md'), prefix) == ['deep\\deeper\\z.md']
	assert walk_ext(folder, '.nothing') == []
	// The ending is matched against the name, never against the path that leads to it.
	assert walk_ext(folder, '\\file.txt') == []
	assert walk_ext(folder, 'sub\\in_sub.txt') == []
	// A directory is never an entry, also when its name ends as asked for.
	assert walk_ext_test_names(walk_ext(folder, 'deeper'), prefix) == []
	assert walk_ext_test_names(walk_ext(folder, 'ink'), prefix) == ['link']
	// The root is read by its name, so a root that is a link to a directory is listed.
	assert walk_ext(prefix + 'link', '.txt') == [prefix + 'link\\in_sub.txt']
}

// walk_ext keeps the root as the caller wrote it, and reads it by its name. Every spelling of
// the root gives the paths, byte for byte and in the same order, that the walk gives which
// looks every entry up by name, which is what walk_ext was on Windows before.
fn test_walk_ext_returns_for_every_spelling_of_the_root_what_the_walk_by_name_returns() {
	folder := walk_ext_test_tree('walk_ext_roots')!
	old_wd := getwd()
	defer {
		chdir(old_wd) or {}
		walk_ext_test_tree_remove(folder)
	}
	name := file_name(folder)
	chdir(dir(folder))!
	mut roots := [
		folder,
		folder + '\\',
		folder + '\\\\',
		folder + '/',
		folder + '\\.',
		folder + '\\sub\\..',
		folder.replace('\\', '/'),
		folder.replace('\\', '/') + '/',
		folder.to_upper(),
		'\\\\?\\' + folder,
		'\\\\?\\' + folder + '\\',
		name,
		name + '\\',
		name + '/',
		'.\\' + name,
		'./' + name,
		folder[..2] + name,
		folder[2..],
		// A link to a directory is listed when it is the root.
		folder + '\\link',
		folder + '\\link\\',
		// What is no directory is no root.
		folder + '\\file.txt',
		folder + '\\file.txt\\',
		folder + '\\missing',
		'',
	]
	// The last four are read with the folder itself as the current one.
	roots << ['.', '.\\', 'sub', 'sub\\..\\deep']
	mut compared := 0
	for i, root in roots {
		if i == roots.len - 4 {
			chdir(folder)!
		} else if i == 0 {
			chdir(dir(folder))!
		}
		for ext in ['', '.txt', '.md', '\\in_sub.txt', 'sub\\in_sub.txt'] {
			for hidden in [false, true] {
				mut by_name := []string{}
				impl_walk_ext(root, ext, mut by_name, hidden: hidden)
				what := 'root `${root}`, ext `${ext}`, hidden: ${hidden}'
				assert walk_ext(root, ext, hidden: hidden) == by_name, what
				compared += by_name.len
			}
		}
	}
	// The walk by name found entries, so equal results are not two empty ones.
	assert compared > 200
}

// A plain path loses a space at the end of its last part. The walk by name therefore read the
// folder `gsp ` as the folder `gsp` beside it, and reported the files of `gsp` under both.
// walk_ext opens a folder below the root the way its entries are read, as walk does.
fn test_walk_ext_lists_a_folder_whose_name_ends_in_a_space_as_itself() {
	root := join_path(vtmp_dir(), 'walk_ext_space_${getpid()}')
	extended := r'\\?\' + root
	exec(['cmd', '/c', 'rmdir', '/s', '/q', extended])
	mkdir_all(join_path_single(root, 'gsp'))!
	defer {
		exec(['cmd', '/c', 'rmdir', '/s', '/q', extended])
	}
	for folder in ['gsp ', 'solo '] {
		assert exec(['cmd', '/c', 'mkdir', extended + '\\' + folder]).exit_code == 0
	}
	in_plain := root + '\\gsp\\in_plain_gsp.txt'
	in_spaced := root + '\\gsp \\in_gsp_space.txt'
	in_solo := root + '\\solo \\in_solo_space.txt'
	write_file(in_plain, 'p')!
	write_file(r'\\?\' + in_spaced, 's')!
	write_file(r'\\?\' + in_solo, 'o')!
	mut files := walk_ext(root, '.txt')
	files.sort()
	mut expected := [in_plain, in_spaced, in_solo]
	expected.sort()
	assert files == expected
}

// WalkDirSeen collects what walk_dir reports, and can change the tree on the way.
struct WalkDirSeen {
mut:
	lines []string
	// When `at` is reported, `swap_from` is changed: it is denied the listing when `swap_to` is
	// `<deny>`, and otherwise replaced: by a file when `swap_to` is `<file>`, by nothing when it
	// is `<gone>`, by a junction to `swap_to` when that is set, and by a folder with a file
	// `born.txt` in it otherwise.
	at        string
	swap_from string
	swap_to   string
	stop_on   string
	// codes and msgs hold the code and the message of every error reported, in order.
	codes []int
	msgs  []string
}

fn (mut s WalkDirSeen) add(path string, entry WalkDirEntry) WalkDirAction {
	mut line := '${path} ${entry.typ} dir:${entry.is_dir}'
	if entry.name != file_name(path) {
		line += ' NAME:${entry.name}'
	}
	if err := entry.err {
		line += ' err:${err.code()}'
		s.codes << err.code()
		s.msgs << err.msg()
	}
	s.lines << line
	if s.at != '' && path == s.at && s.swap_to == '<deny>' {
		s.at = ''
		// Everyone is denied the right to list it; its attributes stay readable.
		exec(['icacls', s.swap_from, '/deny', '*S-1-1-0:(RD)'])
	} else if s.at != '' && path == s.at {
		s.at = ''
		if is_dir(s.swap_from) {
			rmdir(join_path_single(s.swap_from, 'jump')) or {}
			rmdir_all(s.swap_from) or { panic(err) }
		} else {
			rm(s.swap_from) or { panic(err) }
		}
		if s.swap_to == '<gone>' {
		} else if s.swap_to == '<file>' {
			write_file(s.swap_from, 'x') or { panic(err) }
		} else if s.swap_to != '' {
			walk_ext_test_junction(s.swap_from, s.swap_to)
		} else {
			mkdir(s.swap_from) or { panic(err) }
			write_file(join_path_single(s.swap_from, 'born.txt'), 'x') or { panic(err) }
		}
	}
	if s.stop_on != '' && line.contains(s.stop_on) {
		return .stop
	}
	return .proceed
}

// walk_dir_test_lines is what walk_dir reports for `root`, with `prefix` cut off every line.
fn walk_dir_test_lines(root string, prefix string, mut seen WalkDirSeen) []string {
	// `seen` is a mut parameter here, so the callback writes through to the caller's value.
	walk_dir(root, seen.add) or { panic(err) }
	return seen.lines.map(it.replace(prefix, ''))
}

// Every entry comes with what the listing of its directory says it is, in lexical order: a
// directory, a file, and a link for a junction, which is reported and not entered.
fn test_walk_dir_reports_what_the_listing_says_an_entry_is() {
	folder := walk_ext_test_tree('walk_dir_kinds')!
	defer {
		walk_ext_test_tree_remove(folder)
	}
	prefix := folder + '\\'
	expected := [
		'${folder} directory dir:true',
		'.dot.txt regular dir:false',
		'.hidden directory dir:true',
		'.hidden\\in_hidden.txt regular dir:false',
		'deep directory dir:true',
		'deep\\deeper directory dir:true',
		'deep\\deeper\\z.md regular dir:false',
		'deep\\jump symbolic_link dir:false',
		'empty directory dir:true',
		'file.txt regular dir:false',
		'link symbolic_link dir:false',
		'sub directory dir:true',
		'sub\\in_sub.txt regular dir:false',
	]
	mut seen := WalkDirSeen{}
	assert walk_dir_test_lines(folder, prefix, mut seen) == expected
	// The root is read by its name, in every spelling, and the paths start with it as norm_path
	// writes it.
	for root in [folder + '\\', folder + '\\\\', folder.replace('\\', '/'), folder + '/',
		folder + '\\sub\\..'] {
		mut again := WalkDirSeen{}
		assert walk_dir_test_lines(root, prefix, mut again) == expected, root
	}
	// A root that is a link is reported as one, and is not entered.
	mut linked := WalkDirSeen{}
	assert walk_dir_test_lines(prefix + 'link', prefix, mut linked) == [
		'link symbolic_link dir:false',
	]
	// A link that leads nowhere is listed as a link like any other, and comes with no error.
	walk_ext_test_junction(prefix + 'empty\\dangling', prefix + 'nowhere')
	defer {
		rmdir(prefix + 'empty\\dangling') or {}
	}
	mut dangling := WalkDirSeen{}
	assert walk_dir_test_lines(folder, prefix, mut dangling).filter(it.starts_with('empty')) == [
		'empty directory dir:true',
		'empty\\dangling symbolic_link dir:false',
	]
	// A root that is a file is the one entry of its walk.
	mut file := WalkDirSeen{}
	assert walk_dir_test_lines(prefix + 'file.txt', prefix, mut file) == [
		'file.txt regular dir:false',
	]
}

// A directory is reported and then listed. When the callback, or another process, replaces it
// by a link in between, the link is not followed: nothing below it is reported.
fn test_walk_dir_does_not_enter_a_directory_that_became_a_link() {
	folder := walk_ext_test_tree('walk_dir_to_link')!
	defer {
		rmdir(join_path_single(folder, 'deep')) or {}
		walk_ext_test_tree_remove(folder)
	}
	prefix := folder + '\\'
	// `deep` is replaced when it is reported itself, and when an entry before it is. A link that
	// leads nowhere is not followed either, so that it can not be listed is no error to report.
	for i, at in ['deep', '.hidden', 'deep'] {
		if i > 0 {
			rmdir(prefix + 'deep') or {}
			mkdir_all(prefix + 'deep\\deeper')!
			write_file(prefix + 'deep\\deeper\\z.md', 'x')!
		}
		mut seen := WalkDirSeen{
			at:        prefix + at
			swap_from: prefix + 'deep'
			swap_to:   prefix + if i == 2 { 'nowhere' } else { 'sub' }
		}
		lines := walk_dir_test_lines(folder, prefix, mut seen)
		what := 'case ${i}: ${lines}'
		assert 'deep directory dir:true' in lines, what
		assert lines.filter(it.starts_with('deep\\')) == [], what
		assert lines.filter(it.starts_with('deep ')).len == 1, what
		assert lines.filter(it.contains(' err:')) == [], what
		assert 'sub\\in_sub.txt regular dir:false' in lines, what
	}
}

// What the listing called a file is reported as one and is not entered, also when it has become
// a directory by the time the walk reaches it.
fn test_walk_dir_does_not_enter_what_was_listed_as_a_file() {
	folder := walk_ext_test_tree('walk_dir_to_folder')!
	defer {
		walk_ext_test_tree_remove(folder)
	}
	prefix := folder + '\\'
	mut seen := WalkDirSeen{
		at:        prefix + 'empty'
		swap_from: prefix + 'file.txt'
	}
	lines := walk_dir_test_lines(folder, prefix, mut seen)
	assert 'file.txt regular dir:false' in lines
	assert lines.filter(it.starts_with('file.txt\\')) == []
	// The root is not listed by anything, so it is looked up, and is entered as what it is.
	mut again := WalkDirSeen{}
	assert 'born.txt regular dir:false' in walk_dir_test_lines(prefix + 'file.txt',
		prefix + 'file.txt\\', mut again)
}

// walk_ext_test_sweep removes what an earlier run of a test named `name` left behind in the
// temporary folder: a panic ends a test without running its defers, and these tests deny the
// listing of a folder, which keeps the folder from being removed. A folder of this run is left.
fn walk_ext_test_sweep(name string) {
	for entry in ls(vtmp_dir()) or { [] } {
		if !entry.starts_with(name + '_') || entry == '${name}_${getpid()}' {
			continue
		}
		folder := r'\\?\' + join_path_single(vtmp_dir(), entry)
		exec(['icacls', folder, '/remove:d', '*S-1-1-0', '/t', '/c', '/q'])
		exec(['cmd', '/c', 'rmdir', '/s', '/q', folder])
	}
}

// walk_dir_test_reason is the message walk_dir gives for a directory `path` it can not list
// for the reason `code`.
fn walk_dir_test_reason(path string, code int) string {
	return 'walk_dir could not list "${path}": ' + get_error_msg(code)
}

// A directory that walk_dir reported and then can not list is reported a second time, with the
// reason, whatever the cause; the reason is about the directory the walk opened, with the code
// Windows gave for it. An empty directory, and one replaced by a link, which is not followed,
// are reported once. `.stop` from the second report ends the walk.
fn test_walk_dir_reports_why_a_directory_can_not_be_listed() {
	walk_ext_test_sweep('walk_dir_causes')
	folder := walk_ext_test_tree('walk_dir_causes')!
	empty := join_path_single(folder, 'empty')
	defer {
		exec(['icacls', empty, '/remove:d', '*S-1-1-0'])
		rmdir(empty) or {}
		walk_ext_test_tree_remove(folder)
	}
	prefix := folder + '\\'
	// What is done to `empty` when it is reported, and the codes its second report may carry.
	// A path that is gone gives ERROR_FILE_NOT_FOUND or ERROR_PATH_NOT_FOUND; none for no report.
	causes := {
		'':          []int{}
		'<gone>':    [2, 3]
		'<file>':    [267]
		'<deny>':    [5]
		'sub':       []int{}
		'<nowhere>': []int{}
	}
	for swap_to, codes in causes {
		mut seen := WalkDirSeen{
			at:        if swap_to == '' { '' } else { empty }
			swap_from: empty
			swap_to:   if swap_to == '<nowhere>' {
				prefix + 'nowhere'
			} else if swap_to == 'sub' {
				prefix + 'sub'
			} else {
				swap_to
			}
		}
		lines := walk_dir_test_lines(folder, prefix, mut seen)
		// The deny is undone right away: a panic before the defer would leave it in place.
		exec(['icacls', empty, '/remove:d', '*S-1-1-0'])
		what := 'cause `${swap_to}`: ${lines}'
		reports := lines.filter(it.starts_with('empty '))
		assert 'file.txt regular dir:false' in lines, what
		if codes.len == 0 {
			assert reports == ['empty directory dir:true'], what
			assert seen.codes == [], what
		} else {
			assert reports.len == 2, what
			assert reports[0] == 'empty directory dir:true', what
			assert seen.codes.len == 1 && seen.codes[0] in codes, what
			assert seen.msgs == [walk_dir_test_reason(empty, seen.codes[0])], what
		}
		// Back to an empty directory for the next cause.
		rmdir(empty) or { rm(empty) or {} }
		mkdir(empty)!
	}
	// `.stop` from the second report ends the walk before the entries after `empty`.
	mut stopped := WalkDirSeen{
		at:        empty
		swap_from: empty
		swap_to:   '<gone>'
		stop_on:   ' err:'
	}
	stopped_lines := walk_dir_test_lines(folder, prefix, mut stopped)
	assert stopped_lines.last().starts_with('empty directory dir:true err:'), stopped_lines.str()
	assert 'file.txt regular dir:false' !in stopped_lines
}

// A directory whose name ends in a space and that may not be listed is reported a second time
// with the reason it has, access denied, and not with that of a lookup by its name, which
// Windows reads without the space and finds nothing under.
fn test_walk_dir_gives_the_reason_of_a_directory_whose_name_ends_in_a_space() {
	walk_ext_test_sweep('walk_dir_space_denied')
	root := join_path(vtmp_dir(), 'walk_dir_space_denied_${getpid()}')
	extended := r'\\?\' + root
	exec(['cmd', '/c', 'rmdir', '/s', '/q', extended])
	mkdir_all(root)!
	locked := extended + '\\q '
	defer {
		exec(['icacls', locked, '/remove:d', '*S-1-1-0'])
		exec(['cmd', '/c', 'rmdir', '/s', '/q', extended])
	}
	assert exec(['cmd', '/c', 'mkdir', locked]).exit_code == 0
	denied := exec(['icacls', locked, '/deny', '*S-1-1-0:(RD)'])
	if denied.exit_code != 0 {
		exec(['icacls', locked, '/remove:d', '*S-1-1-0'])
		eprintln('> skipping ${@FN}: could not deny the listing of ${locked}: ${denied.output}')
		return
	}
	mut seen := WalkDirSeen{}
	lines := walk_dir_test_lines(root, root + '\\', mut seen)
	exec(['icacls', locked, '/remove:d', '*S-1-1-0'])
	assert lines == ['${root} directory dir:true', 'q  directory dir:true',
		'q  directory dir:true err:5']
	assert seen.msgs == [walk_dir_test_reason(root + '\\q ', 5)]
}

// An empty directory is reported once, with no error, also when its name ends in a space and
// a file has the name without the space beside it. A walk that looked for it by its name would
// find that file, or nothing, and report a directory that can not be listed.
fn test_walk_dir_reports_an_empty_directory_whose_name_ends_in_a_space_once() {
	root := join_path(vtmp_dir(), 'walk_dir_space_${getpid()}')
	extended := r'\\?\' + root
	exec(['cmd', '/c', 'rmdir', '/s', '/q', extended])
	mkdir_all(root)!
	defer {
		exec(['cmd', '/c', 'rmdir', '/s', '/q', extended])
	}
	for name in ['lone ', 'twin '] {
		assert exec(['cmd', '/c', 'mkdir', extended + '\\' + name]).exit_code == 0
	}
	write_file(join_path_single(root, 'twin'), 'x')!
	mut seen := WalkDirSeen{}
	assert walk_dir_test_lines(root, root + '\\', mut seen) == [
		'${root} directory dir:true',
		'lone  directory dir:true',
		'twin regular dir:false',
		'twin  directory dir:true',
	]
	// When such a directory is removed once it was reported, it is reported a second time, also
	// when a directory with the name without the space is beside it, which `ls` would list.
	mkdir_all(join_path(root, 'side', 'in_side'))!
	assert exec(['cmd', '/c', 'mkdir', extended + '\\side ']).exit_code == 0
	mut gone := WalkDirSeen{
		at:        root + '\\side '
		swap_from: extended + '\\side '
		swap_to:   '<gone>'
	}
	lines := walk_dir_test_lines(root, root + '\\', mut gone)
	// `side` and what is in it are listed as well, under their own name.
	assert 'side\\in_side directory dir:true' in lines, lines.str()
	reports := lines.filter(it.starts_with('side  '))
	assert reports.len == 2, lines.str()
	assert reports[0] == 'side  directory dir:true'
	assert gone.codes.len == 1 && gone.codes[0] in [2, 3], lines.str()
	assert gone.msgs == [walk_dir_test_reason(root + '\\side ', gone.codes[0])]
}
