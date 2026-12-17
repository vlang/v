module ma

#flag -I @VMODROOT/ma
#include "ma.h"

@[typedef]
pub struct C.ma_device_id {
pub mut:
	id int
}

@[typedef]
pub struct C.ma_device_config {
pub mut:
	playback struct {
	pub mut:
		pDeviceID &C.ma_device_id
		channels  int
		detail    struct {
		pub mut:
			rate int
		}
	}
	capture  struct {
	pub mut:
		pDeviceID &C.ma_device_id
		channels  int
	}
	kw       struct {
	pub mut:
		log  i32
		read struct {
		pub mut:
			x i32
		}
	}
	slots    [2]struct {
	pub mut:
		z i32
	}
	extra    &struct {
	pub mut:
		w i32
	}
	// Only newer versions of the header have this member. Nothing uses it, so the
	// generated C does not refer to it.
	newer struct {
	pub mut:
		a i32
	}
}

fn C.ma_device_id_value(id &C.ma_device_id) int
fn C.ma_playback_size() int
fn C.ma_make_config(channels int) C.ma_device_config
fn C.ma_playback_format(config &C.ma_device_config) int

// device_id_value returns the id that `id` points to.
pub fn device_id_value(id &C.ma_device_id) int {
	return C.ma_device_id_value(id)
}

// playback_size returns the size of the C member `playback`.
pub fn playback_size() int {
	return C.ma_playback_size()
}

// make_config returns a C config with `channels` playback channels.
pub fn make_config(channels int) C.ma_device_config {
	return C.ma_make_config(channels)
}

// playback_format returns the playback member that the V declaration leaves out.
pub fn playback_format(config &C.ma_device_config) int {
	return C.ma_playback_format(config)
}

// run is the shape from issue #33902.
pub fn run() int {
	mut cfg := C.ma_device_config{}
	cfg.playback.channels = 2
	p := cfg.playback
	return p.channels
}
