module os

// walk_ext_test_tree makes a folder for the tests of walk_ext and walk_dir on Windows:
//   .dot.txt  .hidden\in_hidden.txt  deep\deeper\z.md  empty\  file.txt  sub\in_sub.txt
//   link -> sub and deep\jump -> sub (junctions)
// The caller removes it with walk_ext_test_tree_remove.
fn walk_ext_test_tree(name string) !string {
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
	// When `at` is reported, `swap_from` is replaced: by a junction to `swap_to` when that is
	// set, by a file when `swap_to` is `<file>`, by nothing when it is `<gone>`, and by a folder
	// with a file `born.txt` in it otherwise.
	at        string
	swap_from string
	swap_to   string
	stop_on   string
	// msgs holds the message of every error reported, in order.
	msgs []string
}

fn (mut s WalkDirSeen) add(path string, entry WalkDirEntry) WalkDirAction {
	mut line := '${path} ${entry.typ} dir:${entry.is_dir}'
	if entry.name != file_name(path) {
		line += ' NAME:${entry.name}'
	}
	if err := entry.err {
		line += ' err:${err.code()}'
		s.msgs << err.msg()
	}
	s.lines << line
	if s.at != '' && path == s.at {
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

// A directory that can not be listed is reported a second time, with the reason, and `.stop`
// from that report ends the walk. An empty directory is reported once, with no error.
fn test_walk_dir_reports_a_directory_it_can_not_list() {
	folder := walk_ext_test_tree('walk_dir_denied')!
	locked := join_path_single(folder, 'deep')
	defer {
		exec(['icacls', locked, '/remove:d', '*S-1-1-0'])
		walk_ext_test_tree_remove(folder)
	}
	prefix := folder + '\\'
	mut empty := WalkDirSeen{}
	assert walk_dir_test_lines(folder, prefix, mut empty).filter(it.starts_with('empty')) == [
		'empty directory dir:true',
	]
	// Deny everyone the right to list the folder; its attributes stay readable.
	denied := exec(['icacls', locked, '/deny', '*S-1-1-0:(RD)'])
	mut listable := denied.exit_code != 0
	if _ := ls(locked) {
		listable = true
	}
	if listable {
		eprintln('> skipping ${@FN}: could not make ${locked} unlistable')
		return
	}
	mut seen := WalkDirSeen{}
	lines := walk_dir_test_lines(folder, prefix, mut seen)
	reports := lines.filter(it.starts_with('deep'))
	assert reports.len == 2, reports.str()
	assert reports[0] == 'deep directory dir:true'
	assert reports[1].starts_with('deep directory dir:true err:'), reports[1]
	assert !reports[1].ends_with('err:0'), reports[1]
	// The reason is the one `ls` gives, as before.
	mut ls_msg := ''
	ls(locked) or { ls_msg = err.msg() }
	assert ls_msg != ''
	assert seen.msgs == [ls_msg]
	assert 'file.txt regular dir:false' in lines
	mut stopped := WalkDirSeen{
		stop_on: ' err:'
	}
	stopped_lines := walk_dir_test_lines(folder, prefix, mut stopped)
	assert stopped_lines.last().starts_with('deep directory dir:true err:')
	assert 'file.txt regular dir:false' !in stopped_lines
}

// A reported directory that is removed, or replaced by a file, before walk_dir lists it is
// reported a second time, with the reason, as before; it is not taken for an empty directory.
fn test_walk_dir_reports_a_directory_that_went_away_a_second_time() {
	folder := walk_ext_test_tree('walk_dir_gone')!
	defer {
		walk_ext_test_tree_remove(folder)
	}
	prefix := folder + '\\'
	for swap_to in ['<gone>', '<file>'] {
		mut seen := WalkDirSeen{
			at:        prefix + 'empty'
			swap_from: prefix + 'empty'
			swap_to:   swap_to
		}
		lines := walk_dir_test_lines(folder, prefix, mut seen)
		reports := lines.filter(it.starts_with('empty'))
		assert reports.len == 2, '${swap_to}: ${reports}'
		assert reports[0] == 'empty directory dir:true', swap_to
		assert reports[1].starts_with('empty directory dir:true err:'), '${swap_to}: ${reports}'
		assert !reports[1].ends_with('err:0'), '${swap_to}: ${reports}'
		assert 'file.txt regular dir:false' in lines, swap_to
		rm(prefix + 'empty') or {}
		mkdir(prefix + 'empty')!
	}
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
	assert reports[1].starts_with('side  directory dir:true err:'), reports.str()
}
