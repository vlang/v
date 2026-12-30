module main

#flag -framework Foundation
#flag -framework Metal
#flag -fobjc-arc
#include "@VMODROOT/cmd/tools/vgpu/metal.m"

fn C.vgpu_dispatch(shader &char, source &u8, files &u32, sizes &u32, threads &u32, result &u32, object &u8, message &char) int

fn dispatch_metal(batch Batch, mut job Dispatch) ! {
	shader := $embed_file('bindings.metal').to_string() +
		$embed_file('frontend.h').to_string() + $embed_file('arm64.h').to_string() +
		$embed_file('macho.h').to_string() + $embed_file('dispatch.metal').to_string()
	mut message := [4096]u8{}
	if C.vgpu_dispatch(&char(shader.str), batch.bytes.data, batch.offsets.data, &job.sizes[0],
		&job.threads[0], &job.state[0], job.object.data, &char(&message[0])) == 0 {
		// The Metal bridge always NUL-terminates this buffer.
		return error(unsafe { cstring_to_vstring(&char(&message[0])) })
	}
}
