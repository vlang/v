module driver

import os
import time
import v.cmdexec
import v.modulecache
import v.pref

fn test_c_flags_after_preprocessing_drop_macros_and_folders_of_headers() {
	assert c_flags_after_preprocessing([])? == []
	assert c_flags_after_preprocessing(['-std=gnu11', '-fPIC', '-w', '-O2', '-pthread'])? == [
		'-std=gnu11',
		'-fPIC',
		'-w',
		'-O2',
		'-pthread',
	]
	assert c_flags_after_preprocessing(['-DA=1', '-D', 'B', '-UC', '-U', 'D', '-Ia', '-I', 'b',
		'-isystem', 'c', '-isystemd', '-iquote', 'e', '-iquotef', '-idirafter', 'g', '-Og'])? == ['-Og']
	// The operand of a flag is not a flag.
	assert c_flags_after_preprocessing(['-target', '-D', '-arch', '-I', '-mllvm', '-E', '-isysroot',
		'-include'])? == ['-target', '-D', '-arch', '-I', '-mllvm', '-E', '-isysroot', '-include']
	assert c_flags_after_preprocessing(['-D', '-include', '-g'])? == ['-g']
	for flag in ['@flags.rsp', '-Wp,-DA', '-Xpreprocessor', '-Xclang', '-include', '-includea.h',
		'-imacros', '-include-pch', '-fmodules', '-fmodule-map-file=a', '-fprofile-use=a',
		'-fprofile-generate', '--coverage', '-ftest-coverage', '-fplugin=a', '-save-temps', '-MD',
		'-E', '-x', '-xc++', '-dD', '--config', '-specs=a', '-g3', '-ggdb3'] {
		if flags := c_flags_after_preprocessing(['-g', flag, 'operand']) {
			assert false, '${flag}: ${flags}'
		}
	}
}

fn test_c_preprocessed_signature_is_that_of_the_text() {
	root := os.join_path(os.vtmp_dir(), 'c_preprocessed_signature_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'text.i')
	if signature := c_preprocessed_signature(path) {
		assert false, signature
	}
	mut seen := map[string]bool{}
	padding := ' '.repeat(64 * 1024)
	for text in ['', ' ', '  ', 'int a;', 'int b;', padding, padding + 'a', padding + 'b', '"file.inc"'] {
		os.write_file(path, text)!
		signature := c_preprocessed_signature(path)?
		assert signature == c_preprocessed_signature(path)?
		assert signature !in seen
		seen[signature] = true
	}
	// The assembler looks for these files in the folders of headers.
	for directive in ['.incbin "a"', '.include "a"', '.INCBIN "a"'] {
		for start in 0 .. directive.len {
			os.write_file(path, padding[start..] + directive)!
			if signature := c_preprocessed_signature(path) {
				assert false, '${directive} at ${start}: ${signature}'
			}
		}
	}
}

fn test_c_objects_are_shared_by_flags_that_make_the_same_text_of_the_source() ! {
	$if windows {
		return
	}
	compiler := os.find_abs_path_of_executable('cc') or { return }
	mut stats := CObjectCacheStats{}
	if c_object_compiler_is_tinycc(compiler, mut stats) {
		return
	}
	// A file of the checkout changed long ago.
	source := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'modulecache', 'file_metadata.c'))
	if !modulecache.file_unchanged_since(source, time.utc().unix()) {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'c_preprocessed_object_${os.getpid()}')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(cache)!
	defer { os.rmdir_all(root) or {} }
	mut objects := []string{}
	flag_sets := [['-DUNUSED=1', '-I', root], ['-I' + cache, '-DUNUSED=2'], ['-O1', '-DUNUSED=1'],
		['-Dv3_modulecache_file_metadata=other_name'], ['-O1', '-I', cache], ['-O1', '-DUNUSED=2']]
	for flags in flag_sets {
		plan := CObjectFlagPlan{
			cache_dir:    cache
			common_flags: flags
		}
		for _ in 0 .. 2 {
			objects << compile_cached_c_source_object(source.all_before_last('.') + '.o', source,
				'c', &plan, '', '', false, '', [], pref.host_target(), compiler, false, root, mut
				stats)!
		}
	}
	assert stats.dependency_scan_fallbacks == 0
	for i := 0; i < objects.len; i += 2 {
		assert os.is_file(objects[i])
		assert objects[i] == objects[i + 1] // by its manifest
	}
	assert objects[0] == objects[2]
	// GCC 9 emits different command-line line markers when there is no -D flag.
	// Compare the actual opaque preprocessor output, not just the presumed C tokens.
	mut texts := []string{}
	for index in [2, 4] {
		text_path := os.join_path(root, 'comparison_${index}.i')
		dep_path := os.join_path(root, 'comparison_${index}.d')
		mut args := ['-std=gnu11', '-fwrapv', '-w']
		args << flag_sets[index]
		args << ['-x', 'c', '-E', '-MD', '-MF', dep_path, '-MT', 'v3cache', '-o', text_path, source]
		result := cmdexec.run(compiler, args)
		assert result.exit_code == 0, result.output
		texts << os.read_file(text_path)!
	}
	same_text := texts[0] == texts[1]
	assert (objects[4] == objects[8]) == same_text
	// Always require sharing for two unused macro values at the same optimization level.
	assert objects[4] == objects[10]
	assert objects[0] != objects[4]
	assert objects[0] != objects[6]
	assert os.read_bytes(objects[0])! != os.read_bytes(objects[6])!
	assert objects[8] != objects[0]
	assert objects[8] != objects[6]
	expected_misses := if same_text { 3 } else { 4 }
	assert stats.misses == expected_misses
	assert stats.dependency_scans == 6
	assert stats.dependency_manifest_hits == 6
	// What the preprocessor wrote does not stay.
	assert os.ls(cache)!.filter(it.contains('.tmp.')) == []

	// A file that changed moments ago may change again without a trace: its objects are named
	// by the contents that it had before and after they were compiled.
	fresh := os.join_path(root, 'fresh.c')
	os.write_file(fresh, 'int fresh_value(void) { return 1; }\n')!
	assert share_preprocessed_c_object(cache, fresh + '.o', fresh, compiler, ['-x', 'c'],
		pref.host_target(), os.join_path(cache, 'fresh.manifest'), mut stats) == none
	// Assembler and other languages are not preprocessed like this.
	for args in [['-x', 'assembler-with-cpp'], ['-x', 'objective-c'], []string{},
		['-include', 'stdio.h', '-x', 'c']] {
		assert share_preprocessed_c_object(cache, source + '.o', source, compiler, args,
			pref.host_target(), os.join_path(cache, 'other.manifest'), mut stats) == none
	}
}

// A C file and a header that defines what the object of the file holds. There are two
// directories, each with a header of its own, and `current`, a symbolic link to the first. The C
// compiler is behind a script that logs its runs and, before and after each, runs `attack.sh` if
// there is one, with `before` or `after` and the kind of run: `listing` (the preprocessor writes
// the text of the source and lists its files), `compile` or `other`.
struct SwappedHeaderCase {
	root     string
	source   string
	one      string // the directory that `current` points to initially
	two      string
	current  string
	header   string // as the source finds it
	object   string
	cache    string
	local    string
	log      string
	attack   string
	done     string // made by an attack when it starts
	compiler string
	args     []string
}

// swapped_header_cases names the cases, and the directory that the source of each finds its
// header in.
const swapped_header_cases = {
	'renamed':        'one'
	'linked':         'current'
	'recorded':       'current'
	'there_and_back': 'current'
	'kept':           'current'
	'busy':           'current'
}

// testsuite_begin makes the files of every case, so that they have settled when the cases run.
fn testsuite_begin() {
	for name, _ in swapped_header_cases {
		new_swapped_header_case(name) or { return }
	}
}

fn testsuite_end() {
	for name, _ in swapped_header_cases {
		os.rmdir_all(swapped_header_root(name)) or {}
	}
}

fn swapped_header_root(name string) string {
	return os.join_path(os.real_path(os.vtmp_dir()), 'c_swapped_header_${os.getpid()}_${name}')
}

// new_swapped_header_case returns the case `name`, and makes its files if they are not there.
// It returns none where the case cannot run.
fn new_swapped_header_case(name string) ?SwappedHeaderCase {
	$if !linux && !macos {
		return none
	}
	cc := os.find_abs_path_of_executable('cc') or { return none }
	mut stats := CObjectCacheStats{}
	if c_object_compiler_is_tinycc(cc, mut stats) {
		return none
	}
	include := swapped_header_cases[name] or { return none }
	root := swapped_header_root(name)
	tree := os.join_path(root, 'tree')
	control := os.join_path(root, 'control')
	c := SwappedHeaderCase{
		root:     root
		source:   os.join_path(tree, 'unit.c')
		one:      os.join_path(tree, 'one')
		two:      os.join_path(tree, 'two')
		current:  os.join_path(tree, 'current')
		header:   os.join_path(tree, include, 'swapped_value.h')
		object:   os.join_path(control, 'unit.o')
		cache:    os.join_path(control, 'cache')
		local:    os.join_path(control, 'local')
		log:      os.join_path(control, 'runs.log')
		attack:   os.join_path(control, 'attack.sh')
		done:     os.join_path(control, 'attack.done')
		compiler: os.join_path(control, 'cc')
		args:     ['-I' + os.join_path(tree, include), '-x', 'c']
	}
	if !os.exists(c.source) {
		c.make(cc) or {
			eprintln('c_swapped_header ${name}: skipped, ${err}')
			return none
		}
	}
	return c
}

// swapped_header_case returns the case `name` once its files, and the directories that lead to
// them, have settled for as long as a build requires.
fn swapped_header_case(name string) ?SwappedHeaderCase {
	c := new_swapped_header_case(name)?
	files := [c.source, c.header, os.join_path(c.two, 'swapped_value.h')]
	above := modulecache.path_identities(c.source)
	for _ in 0 .. 80 {
		now := time.utc().unix()
		if files.all(modulecache.file_unchanged_since(it, now))
			&& modulecache.paths_unchanged_since(files, now, above) {
			return c
		}
		time.sleep(250 * time.millisecond)
	}
	eprintln('c_swapped_header ${name}: skipped, the times of its files did not settle')
	os.rmdir_all(c.root) or {}
	return none
}

fn (c SwappedHeaderCase) make(cc string) ! {
	for dir in [c.one, c.two, c.cache, c.local] {
		os.mkdir_all(dir)!
	}
	os.symlink(c.one, c.current)!
	os.write_file(c.source, '#include <swapped_value.h>\nconst char *v3_swapped_value(void) { return SWAPPED_VALUE; }\n')!
	os.write_file(os.join_path(c.one, 'swapped_value.h'), '#define SWAPPED_VALUE "v3-header-one"\n')!
	os.write_file(os.join_path(c.two, 'swapped_value.h'), '#define SWAPPED_VALUE "v3-header-two"\n')!
	os.write_file(c.compiler, '#!/bin/sh
printf "%s\\n" "$*" >> "${c.log}"
case " $* " in
*" -MD "*) run=listing ;;
*" -c "*) run=compile ;;
*) run=other ;;
esac
if [ -f "${c.attack}" ]; then sh "${c.attack}" before \$run; fi
"${cc}" "$@"
code=$?
if [ -f "${c.attack}" ]; then sh "${c.attack}" after \$run; fi
exit \$code
')!
	os.chmod(c.compiler, 0o755)!
}

// build returns the object of the source for a program that adds `flags`. Each call stands for a
// build of its own, so it does not reuse the file signatures that an earlier call remembered.
fn (c SwappedHeaderCase) build(flags ...string) !string {
	object, _ := c.build_counted(...flags)!
	return object
}

fn (c SwappedHeaderCase) build_counted(flags ...string) !(string, CObjectCacheStats) {
	mut stats := CObjectCacheStats{}
	mut args := flags.clone()
	args << c.args
	object := compile_c_object_with_manifest(c.object, c.source, c.compiler, args, pref.host_target(),
		c.local, c.cache, false, mut stats)!
	return os.read_file(object)!, stats
}

// once returns an attack that runs `commands` at the first `moment` (`after listing`, say).
fn (c SwappedHeaderCase) once(moment string, commands string) string {
	return 'if [ "$1 $2" = "${moment}" ] && [ ! -e "${c.done}" ]; then\n\t: > "${c.done}"\n\t${commands}\nfi\n'
}

fn (c SwappedHeaderCase) runs(flag string) int {
	return (os.read_lines(c.log) or { []string{} }).filter(' ${it} '.contains(' ${flag} ')).len
}

// The object of a source is named by its preprocessed text, and built by a later run of the
// compiler. The two runs read the same files only if nothing changed in between. The times of a
// header do not show that when its directory is renamed, or a link to it is pointed elsewhere:
// the header that is then at the path can be as old as the first.
fn test_header_directory_renamed_after_listing_is_not_shared() ! {
	c := swapped_header_case('renamed') or { return }
	defer { os.rmdir_all(c.root) or {} }
	os.write_file(c.attack, c.once('after listing', 'mv "${c.one}" "${c.one}.away" && mv "${c.two}" "${c.one}"'))!
	first := c.build()!
	assert os.is_file(c.done)
	assert os.read_file(c.header)!.contains('v3-header-two')
	assert first.contains('v3-header-two')
	// The first header is back. The next build must not get the object of the other one.
	os.mv(c.one, c.two)!
	os.mv(c.one + '.away', c.one)!
	assert os.read_file(c.header)!.contains('v3-header-one')
	second := c.build()!
	assert second.contains('v3-header-one')
	assert !second.contains('v3-header-two')
}

fn test_include_link_retargeted_after_listing_is_not_shared() ! {
	c := swapped_header_case('linked') or { return }
	defer { os.rmdir_all(c.root) or {} }
	os.write_file(c.attack, c.once('after listing', 'ln -sfn "${c.two}" "${c.current}"'))!
	first := c.build()!
	assert os.is_file(c.done)
	assert os.read_file(c.header)!.contains('v3-header-two')
	assert first.contains('v3-header-two')
	os.rm(c.current)!
	os.symlink(c.one, c.current)!
	assert os.read_file(c.header)!.contains('v3-header-one')
	second := c.build()!
	assert second.contains('v3-header-one')
	assert !second.contains('v3-header-two')
}

// An object for the text is already in the cache, from another program. The header that takes
// the place of the first after the text is written must not be recorded as what that object was
// built from.
fn test_retargeted_link_is_not_recorded_for_cached_object() ! {
	c := swapped_header_case('recorded') or { return }
	defer { os.rmdir_all(c.root) or {} }
	assert c.build()!.contains('v3-header-one')
	os.write_file(c.attack, c.once('after listing', 'ln -sfn "${c.two}" "${c.current}"'))!
	// A macro that the source does not use: the text is the same, the manifest is another.
	other_program := '-DV3_UNUSED_HERE=1'
	c.build(other_program)!
	assert os.is_file(c.done)
	assert os.read_file(c.header)!.contains('v3-header-two')
	later := c.build(other_program)!
	assert later.contains('v3-header-two')
	assert !later.contains('v3-header-one')
}

// The link is pointed at the other header while the compiler builds the object, and back before
// the files are compared with what they were. The files are the same, and the object is not
// theirs.
fn test_link_retargeted_during_compile_and_back_is_not_shared() ! {
	c := swapped_header_case('there_and_back') or { return }
	defer { os.rmdir_all(c.root) or {} }
	back := 'if [ "$1 $2" = "after compile" ] && [ ! -e "${c.done}.back" ]; then\n\t: > "${c.done}.back"\n\tln -sfn "${c.one}" "${c.current}"\nfi\n'
	os.write_file(c.attack, c.once('before compile', 'ln -sfn "${c.two}" "${c.current}"') + back)!
	first, stats := c.build_counted()!
	assert os.is_file(c.done)
	assert os.is_file(c.done + '.back')
	assert os.read_file(c.header)!.contains('v3-header-one')
	assert first.contains('v3-header-one')
	assert !first.contains('v3-header-two')
	assert stats.input_snapshot_races == 1
	assert c.build()! == first
}

// Without an attack the object is shared as before: a build that has no manifest of it gets it
// by the key of the text, and does not compile. GCC wrote its temporary files to a directory
// above the source moments before; the next test does that on purpose.
fn test_header_through_unchanged_link_is_shared() ! {
	c := swapped_header_case('kept') or { return }
	defer { os.rmdir_all(c.root) or {} }
	first, built := c.build_counted()!
	for file in os.ls(c.cache)! {
		if file.ends_with('.manifest') {
			os.rm(os.join_path(c.cache, file))!
		}
	}
	second, taken := c.build_counted()!
	assert first.contains('v3-header-one')
	assert second == first
	assert c.runs('-MD') == 2
	assert c.runs('-M') == 0
	assert c.runs('-c') == 1
	assert built.misses == 1
	assert built.content_key_hits == 0
	assert taken.misses == 0
	assert taken.content_key_hits == 1
}

// A file that is created in a directory above the source while its object is built changes that
// directory, and not the path to the source or to its header.
fn test_file_created_above_source_does_not_stop_sharing() ! {
	c := swapped_header_case('busy') or { return }
	defer { os.rmdir_all(c.root) or {} }
	created := os.join_path(c.root, 'created_meanwhile')
	os.write_file(c.attack, c.once('after listing', ': > "${created}"'))!
	object, stats := c.build_counted()!
	assert os.is_file(created)
	assert object.contains('v3-header-one')
	assert c.runs('-MD') == 1
	assert c.runs('-M') == 0
	assert c.runs('-c') == 1
	assert stats.misses == 1
	assert stats.input_snapshot_races == 0
}
