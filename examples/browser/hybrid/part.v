module main

// fill writes `len` floats into the buffer allocated by the JS host.
@[export: 'fill']
fn fill(ptr &f32, len int, seed int) {
	for i in 0 .. len {
		unsafe {
			ptr[i] = f32(seed + i)
		}
	}
}

// checksum sums the buffer after the GPU pass.
@[export: 'checksum']
fn checksum(ptr &f32, len int) f32 {
	mut total := f32(0)
	for i in 0 .. len {
		unsafe {
			total += ptr[i]
		}
	}
	return total
}
