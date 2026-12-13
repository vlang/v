#insert "@VMODROOT/cstruct_alias.h"
#include "@VMODROOT/csize.h"
#include "@VMODROOT/iterator.h"

@[typedef]
pub struct C.Camera3D {
}

pub type Camera3D = C.Camera3D
pub type Camera = C.Camera3D

// Update camera position for selected mode
pub fn C.UpdateCamera(camera &Camera, mode i32)

enum CameraMode {
	camera_free
}

fn test_main() {
	mut camera := &Camera{}
	C.UpdateCamera(camera, int(CameraMode.camera_free))

	mut camera3d := &Camera3D{}
	C.UpdateCamera(camera3d, int(CameraMode.camera_free))
}

struct C.Size {
	width  int
	height int
}

type Size = C.Size

fn get_size() C.Size {
	return C.Size{11, 22}
}

fn get_csize() Size {
	return Size(C.Size{11, 22})
}

fn test_return_csize() {
	println(get_size())
	assert true
	println(get_csize())
	assert true
}

struct C.MyCStruct {
mut:
	x int
}

fn (mut self C.MyCStruct) next() ?int {
	if self.x >= 10 {
		return none
	}
	self.x++
	return self.x
}

fn test_iterating_over_cstructs() {
	iter := C.MyCStruct{}
	for x in iter {
		println(x)
		assert true
	}
}
