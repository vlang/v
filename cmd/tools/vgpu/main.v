module main

import encoding.binary
import os
import v.pref
import v.util.version

// Bindings shared by the GPU passes, in device argument order.
enum Buffer {
	source
	files
	result
	tokens
	functions
	code
	object
}

const max_source = 32 * 1024 * 1024
const instance_words = 1 << 19 // InstanceWords in frontend.h
const max_functions = 65536
const need_embed = u32(23)
const need_revision = u32(24)
// The V part of the builtin module. standalone/runtime.m has the same list.
const builtin_sources = ['case.v', 'channel.v', 'equal.v', 'format.v', 'map.v', 'number.v', 'parts.v',
	'string.v', 'support.v', 'text.v']

struct Batch {
mut:
	paths    []string
	bytes    []u8
	offsets  []u32
	modules  []u32
	objects  []string
	revision string = '?' // Unrequested. An empty revision denotes a source archive.
}

fn load_sources(path string) !Batch {
	mut batch := Batch{}
	batch.append_sources(path, 0)!
	return batch
}

fn (mut batch Batch) append_sources(path string, module_id u32) ! {
	mut paths := [path]
	if os.is_dir(path) {
		// Use the portable definitions when a module also has assembly variants.
		paths = pref.get_v_files_from_dir(path, [], 'macos').filter(!it.ends_with('.wasm.v')
			&& !it.ends_with('.amd64.v') && !it.ends_with('.arm64.v') && !it.ends_with('.rv64.v'))
	}
	if paths.len == 0 {
		return error('no V sources in ${path}')
	}
	// Plain sources precede .c.v files. For a matching pair, encode the
	// portable file index so Metal can select definitions by name.
	mut portable := map[string]u32{}
	for file in paths {
		mut tag := module_id
		if file.ends_with('.c.v') {
			tag |= u32(0x80000000)
			if index := portable[file[..file.len - 4] + '.v'] {
				tag = u32(0xa0000000) | index
			}
		} else {
			portable[file] = u32(batch.paths.len)
		}
		batch.append_file(file, tag)!
	}
}

fn (mut batch Batch) append_file(file string, tag u32) ! {
	if os.file_size(file) > max_source {
		return error('file exceeds GPU input limit: ${file}')
	}
	batch.append_bytes(file, os.read_bytes(file)!, tag)!
}

fn (mut batch Batch) append_bytes(file string, source []u8, tag u32) ! {
	if batch.bytes.len + source.len + 4 > max_source {
		return error('GPU input exceeds 32 MiB')
	}
	batch.paths << file
	batch.modules << tag
	if batch.offsets.len == 0 {
		batch.offsets << 0
	}
	batch.bytes << source
	// Pad each file separately so lookahead cannot cross file boundaries.
	batch.bytes << [u8(0), 0, 0, 0]
	batch.offsets << u32(batch.bytes.len)
}

fn (batch Batch) diagnostic(code u32, pos u32) IError {
	messages := [
		'',
		'invalid token or unterminated literal',
		'invalid module or function declaration',
		'unsupported signature',
		'duplicate function',
		'missing fn main()',
		'unbalanced braces',
		'unsupported statement',
		'expected an integer expression',
		'unknown name',
		'invalid call arguments',
		'compiler capacity exceeded',
		'expected a return value',
		'invalid assignment',
		'expected a comparison',
		'unsupported string literal',
		'cannot load imported module',
		'integer literal out of range',
		'type mismatch',
		'expected matching propagation or an or block',
		'cyclic constant initializer',
		'call requires an unsafe block',
		'unsupported floating-point literal',
		'cannot load embedded file',
	]
	message := if code < messages.len { messages[code] } else { 'unknown GPU error ${code}' }
	if pos >= batch.bytes.len {
		return error(message)
	}
	mut file := 0
	for batch.offsets[file + 1] <= pos {
		file++
	}
	prefix := batch.bytes[batch.offsets[file]..pos].bytestr()
	return error('${batch.paths[file]}:${prefix.count('\n') + 1}:${prefix.all_after_last('\n').len + 1}: ${message}')
}

// module_root returns the nearest parent with a v.mod file, or dir if there is none.
fn module_root(dir string) string {
	for parent := dir; true; parent = os.dir(parent) {
		if os.is_file(os.join_path(parent, 'v.mod')) {
			return parent
		}
		if parent == os.dir(parent) {
			break
		}
	}
	return dir
}

// The device ABI is common to the compute backends. Only dispatch needs
// to know how to bind the buffers and launch each pass on a specific GPU.
struct Dispatch {
	sizes   [7]u32
	threads [5]u32
mut:
	state  [8]u32
	object []u8
}

fn compile(mut batch Batch) ![]u8 {
	mut job := dispatch(batch)!
	for job.state[0] in [u32(16), need_embed, need_revision] {
		if job.state[0] == need_revision {
			hash := version.githash(@VMODROOT) or { '' }
			batch.revision = if hash.bytes().all(it.is_hex_digit()) { hash } else { '' }
			job = dispatch(batch)!
			continue
		}
		// The device supplies the literal path span and a stable input tag.
		if job.state[0] == need_embed {
			start := job.state[1]
			name := batch.bytes[start..start + job.state[2]].bytestr()
			mut file := 0
			for batch.offsets[file + 1] <= start {
				file++
			}
			if batch.bytes[start - 1] == `@` {
				source := os.real_path(batch.paths[file])
				text := match name {
					'DIR' { os.dir(source) }
					'VMODROOT' { module_root(os.dir(source)) }
					else { source }
				}
				batch.append_bytes(source, text.bytes(), job.state[3])!
				job = dispatch(batch)!
				continue
			}
			path := if name.starts_with('@VEXEROOT/') {
				os.join_path(@VMODROOT, name.trim_string_left('@VEXEROOT/'))
			} else {
				os.join_path(os.dir(batch.paths[file]), name)
			}
			if os.is_abs_path(name) || !os.is_file(path) {
				return batch.diagnostic(need_embed, start)
			}
			batch.append_file(path, job.state[3])!
			job = dispatch(batch)!
			continue
		}
		// The GPU returns a batch of source spans and module identities.
		count := int(job.state[7])
		if count == 0 || count > job.object.len / 12 {
			return error('invalid import list returned by GPU')
		}
		source_size := batch.bytes.len
		for i in 0 .. count {
			pos := i * 12
			start := binary.little_endian_u32_at(job.object, pos)
			length := binary.little_endian_u32_at(job.object, pos + 4)
			id := binary.little_endian_u32_at(job.object, pos + 8)
			// Methods without their own machine code request the builtin module.
			if length == 0 && count == 1 && id == source_size + 1 {
				batch.append_file(os.join_path(@VMODROOT, 'vlib', 'builtin', 'rune_map.v'), id)!
				for name in builtin_sources {
					batch.append_file(os.join_path(@VMODROOT, 'cmd', 'tools', 'vgpu', 'builtin',
						name), id)!
				}
				continue
			}
			if id == 0 || id >= source_size || start >= source_size || length > source_size - start {
				return error('invalid import span returned by GPU')
			}
			name := batch.bytes[start..start + length].bytestr()
			if !name.bytes().all(it.is_alnum() || it == `_` || it == `.`) {
				return batch.diagnostic(16, start)
			}
			path := name.replace('.', os.path_separator)
			mut dir := os.join_path(os.dir(batch.paths[0]), path)
			if !os.is_dir(dir) {
				dir = os.join_path(@VMODROOT, 'vlib', path)
			}
			if !os.is_dir(dir) {
				return batch.diagnostic(16, start)
			}
			batch.append_sources(dir, id)!
		}
		job = dispatch(batch)!
	}
	if job.state[0] != 0 {
		return batch.diagnostic(job.state[0], job.state[1])
	}
	if job.state[2] == 0 || job.state[2] > job.object.len {
		return error('invalid object size returned by GPU')
	}
	// The GPU appends source spans for linker inputs after the object.
	mut cursor := int(job.state[2])
	if job.state[1] > (job.object.len - cursor) / 8 {
		return error('invalid link input count')
	}
	for _ in 0 .. int(job.state[1]) {
		start := int(binary.little_endian_u32_at(job.object, cursor))
		end := int(binary.little_endian_u32_at(job.object, cursor + 4))
		if start >= end || end > batch.bytes.len {
			return error('invalid link input span')
		}
		name := batch.bytes[start..end].bytestr()
		path := os.join_path(@VMODROOT, if name.ends_with('.c') || name.ends_with('.h') {
			name[..name.len - 1] + 'o'
		} else {
			name
		})
		if path !in batch.objects {
			batch.objects << path
		}
		cursor += 8
	}
	return job.object[..int(job.state[2])]
}

fn dispatch(batch Batch) !Dispatch {
	n := u32(batch.bytes.len)
	// A token per byte, eight instruction slots per byte, a fixed area for the instances of
	// generic functions, plus space for Mach-O headers, relocations and the symbol table.
	mut sizes := [7]u32{}
	sizes[Buffer.source] = n
	sizes[Buffer.files] = u32((batch.offsets.len + batch.modules.len) * 4)
	sizes[Buffer.result] = 32
	sizes[Buffer.tokens] = 12 * n
	// Every function needs at least eight source bytes. Avoid launching
	// the maximum worker count and clearing a large hash table for scripts.
	capacity := if n / 8 + 256 < max_functions { n / 8 + 256 } else { u32(max_functions) }
	sizes[Buffer.functions] = capacity * 64
	sizes[Buffer.code] = 32 * n + 4 * instance_words
	sizes[Buffer.object] = 48 * n + 512
	if sizes[Buffer.object] > 256 * 1024 * 1024 {
		sizes[Buffer.object] = 256 * 1024 * 1024
	}
	threads := [u32(batch.paths.len), 32, capacity, 32, capacity]!
	mut job := Dispatch{
		sizes:   sizes
		threads: threads
	}
	job.state[4] = u32(batch.paths.len)
	job.state[5] = capacity
	job.state[6] = sizes[Buffer.object]
	$if macos && arm64 {
		dispatch_metal(batch, mut job)!
	} $else {
		return error('vgpu requires Metal on arm64 macOS')
	}
	return job
}

fn compile_input(input string, output string) !([]u8, []string) {
	mut batch := load_sources(input)!
	object := compile(mut batch)!
	if os.exists(output) {
		for file in batch.paths {
			if os.same_file(file, output)! {
				return error('input and output must be different')
			}
		}
	}
	for path in batch.objects {
		if os.exists(path) && os.exists(output) && os.same_file(path, output)! {
			return error('input and output must be different')
		}
	}
	return object, batch.objects
}

fn build(input string, output string) ! {
	object, objects := compile_input(input, output)!
	if output.ends_with('.o') {
		os.write_file_array(output, object)!
		return
	}
	obj, mut file := os.create_temp_file('')!
	defer {
		os.rm(obj) or {}
	}
	file.write(object) or {
		file.close()
		return err
	}
	file.close()
	link_object(obj, output, objects)!
}

fn link_object(obj string, output string, extra []string) ! {
	sdk := os.exec(['xcrun', '--sdk', 'macosx', '--show-sdk-path'])
	if sdk.exit_code != 0 {
		return error(sdk.output)
	}
	mut args := ['xcrun', 'ld', '-arch', 'arm64', '-platform_version', 'macos', '11.0', '11.0',
		'-syslibroot', sdk.output.trim_space(), '-o', os.abs_path(output), obj, '-lSystem']
	if extra.any(it.ends_with('.o') && !os.exists(it)) {
		// The program needs C support files that no toolchain has built yet.
		dir := os.join_path(os.temp_dir(), 'vgpu_native_${os.getpid()}')
		os.mkdir(dir)!
		defer(fn) {
			os.rmdir_all(dir) or {}
		}
		script := os.join_path(@VMODROOT, 'cmd', 'tools', 'vgpu', 'standalone', 'native.sh')
		mut command := ['sh', script, @VMODROOT, dir, obj]
		command << extra
		native := os.exec(command)
		if native.exit_code != 0 {
			return error('could not build C support files: ${native.output}')
		}
		args << native.output.split_into_lines()
	} else {
		args << extra
	}
	link := os.exec(args)
	if link.exit_code != 0 {
		return error('link failed: ${link.output}')
	}
}

fn main() {
	$if macos && arm64 {
		if os.args.len == 4 && os.args[1] == '-o' && os.args[3] == 'self' {
			bootstrap(os.args[2]) or {
				eprintln('vgpu: ${err}')
				exit(1)
			}
			return
		}
	}
	if os.args.len != 4 || os.args[1] != '-o' {
		eprintln('usage: vgpu -o <program|file.o> <file.v|directory|self>')
		exit(2)
	}
	build(os.args[3], os.args[2]) or {
		eprintln('vgpu: ${err}')
		exit(1)
	}
}
