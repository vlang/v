module main

import arrays
import encoding.binary
import os
import standalone.builtinfiles
import v.pref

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
const max_functions = 65536

struct Batch {
mut:
	paths       []string
	bytes       []u8
	offsets     []u32
	modules     []u32
	objects     []string
	embed_paths []string
	embed_index []u32
	embed_data  []u32
}

fn load_sources(path string) !Batch {
	mut batch := Batch{}
	batch.append_sources(path, 0)!
	return batch
}

// GPU programs use the portable definitions. Architecture-specific assembly
// files can redeclare those functions, for example math.bits.mul_64.
fn gpu_source_file(path string) bool {
	return !path.ends_with('.arm64.v') && !path.ends_with('.amd64.v')
		&& !path.ends_with('.rv64.v') && !path.ends_with('.native.v')
		&& !path.ends_with('.wasm.v')
}

fn (mut batch Batch) append_sources(path string, module_id u32) ! {
	mut paths := [path]
	if os.is_dir(path) {
		paths = pref.get_v_files_from_dir(path, [], 'macos').filter(gpu_source_file(it))
	}
	if paths.len == 0 {
		return error('no V sources in ${path}')
	}
	if batch.offsets.len > 0 {
		batch.offsets.pop()
	}
	for file in paths {
		batch.paths << file
		// The token index fits in 25 bits. Match the standalone reader's file flag.
		batch.modules << if file.ends_with('.c.v') {
			module_id | u32(0x80000000)
		} else {
			module_id
		}
		if os.file_size(file) > max_source {
			return error('file exceeds GPU input limit: ${file}')
		}
		source := os.read_bytes(file)!
		if batch.bytes.len + source.len + 4 > max_source {
			return error('GPU input exceeds 32 MiB')
		}
		batch.offsets << u32(batch.bytes.len)
		batch.bytes << source
		// Pad each file separately so lookahead cannot cross file boundaries.
		batch.bytes << [u8(0), 0, 0, 0]
	}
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
		'cannot redeclare a built-in type',
		'cannot load embedded file',
		'unsupported embedded string',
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

// The device ABI is common to the compute backends. Only dispatch needs
// to know how to bind the buffers and launch each pass on a specific GPU.
struct Dispatch {
	sizes   [7]u32
	threads [5]u32
mut:
	state  [8]u32
	object []u8
}

// The device supplies the literal path span and owning source file. Keep
// payloads separate from lexed input, including when more imports follow.
fn (mut batch Batch) load_embed(start u32, length u32, owner u32) ! {
	if length == 0 || start >= batch.bytes.len || length > batch.bytes.len - start
		|| owner > batch.paths.len {
		return error('invalid GPU embed request')
	}
	base := if owner == batch.paths.len { @VMODROOT } else { os.dir(batch.paths[owner]) }
	path := os.join_path(base, batch.bytes[start..start + length].bytestr())
	remaining := max_source - batch.embed_data.len * 4
	if !os.is_file(path) || os.file_size(path) >= remaining {
		return batch.diagnostic(24, start)
	}
	mut data := os.read_bytes(path) or { return batch.diagnostic(24, start) }
	if data.len >= remaining { return batch.diagnostic(24, start) }
	if u8(0) in data { return batch.diagnostic(25, start) }
	batch.embed_paths << path
	batch.embed_index << start
	batch.embed_index << u32(batch.embed_data.len)
	// Include at least one terminator byte even for word-aligned files.
	data << []u8{len: 4 - data.len % 4}
	for i := 0; i < data.len; i += 4 {
		batch.embed_data << binary.little_endian_u32_at(data, i)
	}
}

fn compile(mut batch Batch) ![]u8 {
	mut job := dispatch(batch)!
	for job.state[0] == 16 || job.state[0] == 24 {
		if job.state[0] == 24 {
			batch.load_embed(job.state[1], job.state[2], job.state[3])!
			job = dispatch(batch)!
			continue
		}
		// A built-in request carries a file mask instead of an import span.
		if job.state[3] == builtinfiles.scope {
			for group := 1; group <= builtinfiles.last_group; group *= 2 {
				if job.state[2] & u32(group) == 0 { continue }
				file := os.join_path(@VMODROOT, builtinfiles.path(group))
				batch.append_sources(file, job.state[3] + u32(group))!
			}
			job = dispatch(batch)!
			continue
		}
		// The device identified the import and returns its source span and
		// token index. Resolve files relative to the program, then vlib.
		start := job.state[1]
		name := batch.bytes[start..start + job.state[2]].bytestr()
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
		batch.append_sources(dir, job.state[3])!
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
	// A token per byte, eight instruction slots per byte, plus space for
	// Mach-O headers, relocations and the symbol table.
	mut sizes := [7]u32{}
	sizes[Buffer.source] = n
	sizes[Buffer.files] = u32((batch.offsets.len + batch.modules.len + 2 + batch.embed_index.len + batch.embed_data.len) * 4)
	sizes[Buffer.result] = 32
	sizes[Buffer.tokens] = 12 * n
	// Every function needs at least eight source bytes. Avoid launching
	// the maximum worker count and clearing a large hash table for scripts.
	capacity := if n / 8 < max_functions { n / 8 + 1 } else { u32(max_functions) }
	sizes[Buffer.functions] = capacity * 64
	sizes[Buffer.code] = 32 * n
	sizes[Buffer.object] = 48 * n + 512 + u32(batch.embed_data.len * 4)
	if sizes[Buffer.object] > 256 * 1024 * 1024 {
		sizes[Buffer.object] = 256 * 1024 * 1024
	}
	threads := [u32(batch.paths.len), 1, capacity, 1, capacity]!
	mut job := Dispatch{
		sizes:   sizes
		threads: threads
		object:  []u8{len: int(sizes[Buffer.object])}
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
		for file in arrays.append(batch.paths, batch.embed_paths) {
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
	args << extra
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
