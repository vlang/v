// x.can provides a CAN (Controller Area Network) frame model and codec.
//
// The transport is Linux SocketCAN, implemented in can_linux.c.v. On other
// platforms open returns an error, so code that imports x.can still compiles.
module can

// SocketCAN flag bits and id masks, as defined by linux/can.h.
const can_eff_flag = u32(0x8000_0000)
const can_rtr_flag = u32(0x4000_0000)
const can_err_flag = u32(0x2000_0000)
const can_err_mask = u32(0x1FFF_FFFF)
const can_eff_mask = u32(0x1FFF_FFFF)
const can_sff_mask = u32(0x0000_07FF)

// classic CAN payload limit.
const can_max_data_len = 8

// CanFrame is a single classic CAN frame.
pub struct CanFrame {
pub mut:
	id       u32  // arbitration id, without the SocketCAN flag bits
	extended bool // 29-bit extended id, instead of the 11-bit standard id
	remote   bool // remote transmission request
	error    bool // error frame
	data     []u8 // payload, at most 8 bytes for classic CAN
}

// can_id returns the arbitration id packed with the SocketCAN flag bits, as
// stored in the can_id field of a Linux struct can_frame.
pub fn (f CanFrame) can_id() u32 {
	mut id := f.id
	if f.extended {
		id |= can_eff_flag
	}
	if f.remote {
		id |= can_rtr_flag
	}
	if f.error {
		id |= can_err_flag
	}
	return id
}

// frame_from_can_id unpacks a raw SocketCAN can_id and payload into a CanFrame.
pub fn frame_from_can_id(can_id u32, data []u8) CanFrame {
	extended := can_id & can_eff_flag != 0
	is_error := can_id & can_err_flag != 0
	mask := if is_error {
		can_err_mask
	} else if extended {
		can_eff_mask
	} else {
		can_sff_mask
	}
	return CanFrame{
		id:       can_id & mask
		extended: extended
		remote:   can_id & can_rtr_flag != 0
		error:    is_error
		data:     data.clone()
	}
}

// validate checks the frame against classic CAN limits: an 11-bit id for
// standard frames, a 29-bit id for extended and error frames and at most 8 payload bytes.
pub fn (f CanFrame) validate() ! {
	mask := if f.error {
		can_err_mask
	} else if f.extended {
		can_eff_mask
	} else {
		can_sff_mask
	}
	if f.id > mask {
		kind := if f.error {
			'error'
		} else if f.extended {
			'extended'
		} else {
			'standard'
		}
		return error('can: ${kind} id 0x${f.id:x} exceeds 0x${mask:x}')
	}
	if f.data.len > can_max_data_len {
		return error('can: payload of ${f.data.len} bytes exceeds the classic CAN limit of ${can_max_data_len}')
	}
}
