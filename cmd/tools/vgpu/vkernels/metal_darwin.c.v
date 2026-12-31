module main

import os

#flag -framework Foundation
#flag -framework Metal
#flag -fobjc-arc
#include "@VMODROOT/cmd/tools/vgpu/vkernels/metal.m"

fn C.vgpu_dispatch(shader &char, root &char, source &u8, files &u32, sizes &u32, threads &u32, result &u32, object &u8, message &char) int

const device_kernel = generate_device_kernel()

fn generate_device_kernel() string {
	return kernel_source('tokenize.v', $embed_file('device/tokenize.v').to_string()) or { panic(err) } +
		kernel_source('builtins.v', $embed_file('device/builtins.v').to_string()) or { panic(err) } +
		kernel_source('types.v', $embed_file('device/types.v').to_string()) or { panic(err) } +
		kernel_source('imports.v', $embed_file('device/imports.v').to_string()) or { panic(err) } +
		kernel_source('generics.v', $embed_file('device/generics.v').to_string()) or { panic(err) } +
		kernel_source('arrays.v', $embed_file('device/arrays.v').to_string()) or { panic(err) } +
		kernel_source('arm64.v', $embed_file('device/arm64.v').to_string()) or { panic(err) } +
		kernel_source('embed.v', $embed_file('device/embed.v').to_string()) or { panic(err) } +
		kernel_source('pthread.v', $embed_file('device/pthread.v').to_string()) or { panic(err) } +
		kernel_source('atomics.v', $embed_file('device/atomics.v').to_string()) or { panic(err) }
}

fn metal_source() string {
	return $embed_file('bindings.metal').to_string() + device_kernel +
		$embed_file('frontend.h').to_string() + $embed_file('arm64.h').to_string() +
		$embed_file('macho.h').to_string() + $embed_file('dispatch.metal').to_string()
}

fn dispatch_metal(batch Batch, mut job Dispatch) ! {
	shader := metal_source()
	mut message := [4096]u8{}
	mut files := batch.offsets.clone()
	files << batch.modules
	files << u32(batch.embed_index.len / 2)
	files << u32(batch.embed_data.len)
	files << batch.embed_index
	files << batch.embed_data
	root := @VMODROOT
	if C.vgpu_dispatch(&char(shader.str), &char(root.str), batch.bytes.data, files.data, &job.sizes[0],
		&job.threads[0], &job.state[0], job.object.data, &char(&message[0])) == 0 {
		// The Metal bridge always NUL-terminates this buffer.
		return error(unsafe { cstring_to_vstring(&char(&message[0])) })
	}
}

// bootstrap builds the native Metal and file I/O support once. Subsequent
// compilers extract this object from their own image when linking the next one.
fn bootstrap(output string) ! {
	root := os.join_path(@VMODROOT, 'cmd', 'tools', 'vgpu', 'vkernels')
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
	kernel := os.join_path(dir, 'device.metal')
	os.write_file(kernel, device_kernel)!
	native := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0', '-fobjc-arc',
		'-c', os.join_path(root, 'standalone', 'runtime.m'), '-o', rt])
	if native.exit_code != 0 {
		return error('could not build native Metal support: ${native.output}')
	}
	binary := os.join_path(dir, 'v_gpu')
	objects << [rt, '-framework', 'Foundation', '-framework', 'Metal', '-sectcreate', '__DATA',
		'__vgpu_runtime', rt, '-sectcreate', '__DATA', '__vgpu_source', shader, '-sectcreate',
		'__DATA', '__vgpu_device', kernel]
	link_object(obj, binary, objects)!
	os.rename(binary, os.abs_path(output))!
}
