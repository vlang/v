module main

import os

#flag -framework Foundation
#flag -framework Metal
#flag -fobjc-arc
#include "@VMODROOT/cmd/tools/vgpu/metal.m"

fn C.vgpu_start(shader &char, message &char) voidptr
fn C.vgpu_close(ctx voidptr)
fn C.vgpu_submit(ctx voidptr, root &char, revision &char, source &u8, files &u32, sizes &u32, threads &u32, result &u32, message &char) int
fn C.vgpu_output(ctx voidptr) &u8

const compiler_shader = $embed_file('bindings.metal').to_string() +
	$embed_file('frontend.h').to_string() + $embed_file('arm64.h').to_string() +
	$embed_file('macho.h').to_string() + $embed_file('dispatch.metal').to_string()

fn dispatch_metal(batch Batch, mut job Dispatch) ! {
	shader := compiler_shader
	mut message := [4096]u8{}
	context := C.vgpu_start(&char(shader.str), &char(&message[0]))
	if isnil(context) {
		// The Metal bridge always NUL-terminates this buffer.
		return error(unsafe { cstring_to_vstring(&char(&message[0])) })
	}
	defer { C.vgpu_close(context) }
	mut files := batch.offsets.clone()
	files << batch.modules
	root := @VMODROOT
	if C.vgpu_submit(context, &char(root.str), &char(batch.revision.str), batch.bytes.data, files.data, &job.sizes[0],
		&job.threads[0], &job.state[0], &char(&message[0])) == 0 {
		// The Metal bridge always NUL-terminates this buffer.
		return error(unsafe { cstring_to_vstring(&char(&message[0])) })
	}
	if job.state[0] == 0 || job.state[0] == 16 {
		// The bridge checked the object and link spans against the logical
		// buffer size. Copy just those bytes before the context goes away.
		length := if job.state[0] == 16 {
			int(job.state[7] * 12)
		} else {
			int(job.state[2] + job.state[1] * 8)
		}
		job.object = unsafe { C.vgpu_output(context).vbytes(length).clone() }
	}
}

fn has_metal_compiler() bool {
	// Xcode can install the launcher without the optional Metal toolchain.
	return os.exec(['xcrun', '-sdk', 'macosx', 'metal', '--version']).exit_code == 0
		&& os.exec(['xcrun', '--find', 'metallib']).exit_code == 0
}

// bootstrap builds the native Metal and file I/O support once. Subsequent
// compilers extract this object from their own image when linking the next one.
fn bootstrap(output string) ! {
	root := os.join_path(@VMODROOT, 'cmd', 'tools', 'vgpu')
	driver := os.join_path(root, 'standalone', 'driver.c.v')
	object, mut objects := compile_input(driver, output)!
	if output.ends_with('.o') {
		os.write_file_array(output, object)!
		return
	}
	dir := os.join_path(os.dir(os.abs_path(output)), '.vgpu-self-${os.getpid()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	obj := os.join_path(dir, 'driver.o')
	rt := os.join_path(dir, 'runtime.o')
	shader := os.join_path(dir, 'compiler.metal')
	os.write_file_array(obj, object)!
	os.write_file(shader, compiler_shader)!
	native := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0', '-fobjc-arc',
		'-c', os.join_path(root, 'standalone', 'runtime.m'), '-o', rt])
	if native.exit_code != 0 {
		return error('could not build native Metal support: ${native.output}')
	}
	binary := os.join_path(dir, 'v_gpu')
	objects << [rt, '-framework', 'Foundation', '-framework', 'Metal', '-sectcreate', '__DATA',
		'__vgpu_runtime', rt, '-sectcreate', '__DATA', '__vgpu_source', shader]
	// Embed offline Metal IR so the standalone compiler can skip source compilation.
	if has_metal_compiler() {
		air := os.join_path(dir, 'compiler.air')
		lib := os.join_path(dir, 'compiler.metallib')
		for command in [['xcrun', '-sdk', 'macosx', 'metal', '-c', shader, '-o', air],
			['xcrun', '-sdk', 'macosx', 'metallib', air, '-o', lib]] {
			result := os.exec(command)
			if result.exit_code != 0 {
				return error('could not precompile Metal kernels: ${result.output}')
			}
		}
		objects << ['-sectcreate', '__DATA', '__vgpu_library', lib]
	}
	link_object(obj, binary, objects)!
	os.rename(binary, os.abs_path(output))!
}
