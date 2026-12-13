// Anonymous struct members of C structs (issue #33902).
import os
import ma

const base_config = C.ma_device_config{
	playback: struct {
		channels: 7
	}
}

const base_playback = base_config.playback

struct Holder {
mut:
	cfg C.ma_device_config
}

fn playback_channels(cfg C.ma_device_config) int {
	playback := cfg.playback
	return playback.channels
}

fn test_the_issue_shape() {
	assert ma.run() == 2
}

fn test_read_and_write_fields_of_an_anonymous_member() {
	dev := C.ma_device_id{
		id: 42
	}
	mut cfg := C.ma_device_config{}
	cfg.playback.pDeviceID = &dev
	cfg.playback.channels = 2
	cfg.playback.detail.rate = 44100
	assert cfg.playback.channels == 2
	assert cfg.playback.detail.rate == 44100
	assert ma.device_id_value(cfg.playback.pDeviceID) == 42
}

fn test_copy_an_anonymous_member_out_and_back() {
	dev := C.ma_device_id{
		id: 7
	}
	mut cfg := ma.make_config(2)
	cfg.playback.pDeviceID = &dev
	mut playback := cfg.playback
	assert playback.channels == 2
	assert ma.device_id_value(playback.pDeviceID) == 7
	playback.channels = 6
	assert cfg.playback.channels == 2
	cfg.playback = playback
	assert cfg.playback.channels == 6
	// The copy keeps the member that the V declaration leaves out.
	assert ma.playback_format(&cfg) == 9
	assert sizeof(playback) == u32(ma.playback_size())
	detail := cfg.playback.detail
	assert detail.rate == 0
	copy := playback
	assert copy == playback
	assert playback_channels(cfg) == 6
}

fn test_copy_an_anonymous_member_from_values_and_fields() {
	assert ma.make_config(5).playback.channels == 5
	made := ma.make_config(5).playback
	assert made.channels == 5
	mut holder := Holder{
		cfg: ma.make_config(3)
	}
	holder.cfg.capture.channels = 1
	from_field := holder.cfg.playback
	assert from_field.channels == 3
	capture := holder.cfg.capture
	assert capture.channels == 1
	assert ma.context_log_level(4) == 4
}

fn test_members_with_names_that_v_spells_differently() {
	mut cfg := C.ma_device_config{}
	cfg.kw.log = 4
	cfg.kw.read.x = 5
	assert cfg.kw.log == 4
	assert cfg.kw.read.x == 5
	kw := cfg.kw
	assert kw.log == 4
	read := cfg.kw.read
	assert read.x == 5
}

fn test_array_and_pointer_members() {
	mut cfg := C.ma_device_config{}
	cfg.slots[1].z = 8
	slot := cfg.slots[1]
	assert slot.z == 8
	slots := cfg.slots
	assert slots[1].z == 8
	assert cfg.extra == unsafe { nil }
}

fn test_members_that_the_header_lacks() {
	assert ma.many_m12(12) == 12
}

fn test_constants_and_globals_of_anonymous_member_types() {
	assert base_playback.channels == 7
	assert ma.global_capture_channels(2) == 2
}

fn test_initialize_an_anonymous_member() {
	cfg := C.ma_device_config{
		playback: struct {
			channels: 3
		}
	}
	assert cfg.playback.channels == 3
	copy := C.ma_device_config{
		playback: cfg.playback
	}
	assert copy.playback.channels == 3
}

// local_type_scope_part mirrors how the parser spells a path in a generated name.
fn local_type_scope_part(name string) string {
	mut out := []u8{}
	for ch in name {
		if ch.is_alnum() {
			out << ch
		} else if ch == `_` {
			out << `_`
			out << `u`
		} else {
			out << '_x${int(ch).hex()}_'.bytes()
		}
	}
	return out.bytestr()
}

fn test_generated_names_do_not_contain_the_source_path() {
	vexe := @VEXE
	c_file := os.join_path(os.vtmp_dir(), 'anon_member_copy_${os.getpid()}.c')
	defer {
		os.rm(c_file) or {}
	}
	res := os.exec([vexe, '-o', c_file, @FILE])
	assert res.exit_code == 0, res.output
	c := os.read_file(c_file)!
	assert c.contains('ma__AnonStruct_')
	dir := os.real_path(@DIR)
	assert !c.contains(local_type_scope_part(dir))
	assert !c.contains(local_type_scope_part(dir.replace('\\', '/')))
}
