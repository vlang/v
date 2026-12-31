module main

import os

#flag -framework Foundation
#flag -framework Metal
#flag -fobjc-arc
#include "@VMODROOT/cmd/tools/vgpu/metal.m"

fn C.vgpu_start(shader &char, message &char) voidptr
fn C.vgpu_close(ctx voidptr)
fn C.vgpu_submit(ctx voidptr, root &char, source &u8, files &u32, sizes &u32, threads &u32, result &u32, message &char) int
fn C.vgpu_output(ctx voidptr) &u8

fn metal_source() string {
	return $embed_file('bindings.metal').to_string() +
		$embed_file('frontend.h').to_string() + $embed_file('arm64.h').to_string() +
		$embed_file('macho.h').to_string() + $embed_file('dispatch.metal').to_string()
}

fn compile_metal(mut batch Batch) ![]u8 {
	shader := metal_source()
	mut message := [4096]u8{}
	context := C.vgpu_start(&char(shader.str), &char(&message[0]))
	if isnil(context) {
		// The Metal bridge always NUL-terminates this buffer.
		return error(unsafe { cstring_to_vstring(&char(&message[0])) })
	}
	defer { C.vgpu_close(context) }
	return compile_program(mut batch, context)
}

fn dispatch_metal(context voidptr, batch Batch, mut job Dispatch) ! {
	mut message := [4096]u8{}
	mut files := batch.offsets.clone()
	files << batch.modules
	root := @VMODROOT
	if C.vgpu_submit(context, &char(root.str), batch.bytes.data, files.data, &job.sizes[0],
		&job.threads[0], &job.state[0], &char(&message[0])) == 0 {
		// The Metal bridge always NUL-terminates this buffer.
		return error(unsafe { cstring_to_vstring(&char(&message[0])) })
	}
	if job.state[0] == 0 {
		// The bridge checked the object and link spans against the logical
		// buffer size. Copy just those bytes before the context goes away.
		length := int(job.state[2] + job.state[1] * 8)
		job.object = unsafe { C.vgpu_output(context).vbytes(length).clone() }
	}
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
	os.write_file(shader, metal_source())!
	native := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0', '-fobjc-arc',
		'-c', os.join_path(root, 'standalone', 'runtime.m'), '-o', rt])
	if native.exit_code != 0 {
		return error('could not build native Metal support: ${native.output}')
	}
	binary := os.join_path(dir, 'v_gpu')
	objects << [rt, '-framework', 'Foundation', '-framework', 'Metal', '-sectcreate', '__DATA',
		'__vgpu_runtime', rt, '-sectcreate', '__DATA', '__vgpu_source', shader]
	link_object(obj, binary, objects)!
	os.rename(binary, os.abs_path(output))!
}
