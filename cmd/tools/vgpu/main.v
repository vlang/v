module main

import os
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

const max_source = 4 * 1024 * 1024
const max_functions = 4096

struct Batch {
mut:
	paths   []string
	bytes   []u8
	offsets []u32
}

fn load_sources(path string) !Batch {
	mut paths := [path]
	if os.is_dir(path) {
		paths = pref.get_v_files_from_dir(path, [], 'macos')
	}
	if paths.len == 0 {
		return error('no V sources in ${path}')
	}
	mut batch := Batch{ paths: paths }
	for file in paths {
		if os.file_size(file) > max_source {
			return error('file exceeds GPU input limit: ${file}')
		}
		source := os.read_bytes(file)!
		if batch.bytes.len + source.len + 4 > max_source {
			return error('GPU input exceeds 4 MiB')
		}
		batch.offsets << u32(batch.bytes.len)
		batch.bytes << source
		// Pad each file separately so lookahead cannot cross file boundaries.
		batch.bytes << [u8(0), 0, 0, 0]
	}
	batch.offsets << u32(batch.bytes.len)
	return batch
}

fn (batch Batch) diagnostic(code u32, pos u32) IError {
	messages := [
		'',
		'invalid token or unterminated literal',
		'expected a function in module main',
		'unsupported signature (expected int parameters and int or void return)',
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
		'imports are not supported',
		'integer literal out of range',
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

fn compile(batch Batch) ![]u8 {
	n := u32(batch.bytes.len)
	// A token per byte, eight instruction slots per byte, plus space for
	// Mach-O headers, relocations and the symbol table.
	mut sizes := [7]u32{}
	sizes[Buffer.source] = n
	sizes[Buffer.files] = u32(batch.offsets.len * 4)
	sizes[Buffer.result] = 32
	sizes[Buffer.tokens] = 12 * n
	sizes[Buffer.functions] = max_functions * 64
	sizes[Buffer.code] = 32 * n
	sizes[Buffer.object] = 48 * n + 512
	threads := [u32(batch.paths.len), 1, max_functions, 1, max_functions]!
	mut job := Dispatch{
		sizes:   sizes
		threads: threads
		object:  []u8{len: int(sizes[Buffer.object])}
	}
	job.state[4] = u32(batch.paths.len)
	job.state[5] = max_functions
	job.state[6] = sizes[Buffer.object]
	$if macos && arm64 {
		dispatch_metal(batch, mut job)!
	} $else {
		return error('vgpu requires Metal on arm64 macOS')
	}
	if job.state[0] != 0 {
		return batch.diagnostic(job.state[0], job.state[1])
	}
	if job.state[2] == 0 || job.state[2] > job.object.len {
		return error('invalid object size returned by GPU')
	}
	return job.object[..int(job.state[2])]
}

fn build(input string, output string) ! {
	batch := load_sources(input)!
	if os.exists(output) {
		for file in batch.paths {
			if os.same_file(file, output)! {
				return error('input and output must be different')
			}
		}
	}
	object := compile(batch)!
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
	// Pass only the completed Mach-O object to the system linker.
	sdk := os.exec(['xcrun', '--sdk', 'macosx', '--show-sdk-path'])
	if sdk.exit_code != 0 {
		return error(sdk.output)
	}
	link := os.exec(['xcrun', 'ld', '-arch', 'arm64', '-platform_version', 'macos', '11.0', '11.0',
		'-syslibroot', sdk.output.trim_space(), '-o', os.abs_path(output), obj, '-lSystem'])
	if link.exit_code != 0 {
		return error('link failed: ${link.output}')
	}
}

fn main() {
	if os.args.len != 4 || os.args[1] != '-o' {
		eprintln('usage: vgpu -o <program|file.o> <file.v|directory>')
		exit(2)
	}
	build(os.args[3], os.args[2]) or {
		eprintln('vgpu: ${err}')
		exit(1)
	}
}
