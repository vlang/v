module serial

import time

fn test_dcb_and_commtimeouts_match_the_win32_layout() {
	assert sizeof(Dcb) == 28
	assert sizeof(CommTimeouts) == 20
}

fn test_parity_to_dcb() {
	assert parity_to_dcb(.none) == u8(0) // NOPARITY
	assert parity_to_dcb(.odd) == u8(1) // ODDPARITY
	assert parity_to_dcb(.even) == u8(2) // EVENPARITY
	assert parity_to_dcb(.mark) == u8(3) // MARKPARITY
	assert parity_to_dcb(.space) == u8(4) // SPACEPARITY
}

fn test_stop_bits_to_dcb() {
	assert stop_bits_to_dcb(.one) == u8(0) // ONESTOPBIT
	assert stop_bits_to_dcb(.two) == u8(2) // TWOSTOPBITS
}

fn test_flow_control_flags() {
	assert flow_control_flags(.none) == dcb_f_rts_enable
	assert flow_control_flags(.hardware) == dcb_f_outx_cts | dcb_f_rts_handshake
	assert flow_control_flags(.software) == dcb_f_outx | dcb_f_inx | dcb_f_rts_enable
}

fn test_apply_dcb_config_sets_the_managed_fields() {
	mut dcb := Dcb{}
	apply_dcb_config(mut dcb, PortConfig{
		baud_rate:    115200
		data_bits:    7
		parity:       .even
		stop_bits:    .two
		flow_control: .hardware
	})
	assert dcb.baud_rate == 115200
	assert dcb.byte_size == 7
	assert dcb.parity == u8(2)
	assert dcb.stop_bits == u8(2)
	assert (dcb.flags & dcb_f_binary) != 0
	assert (dcb.flags & dcb_f_parity) != 0
	assert (dcb.flags & dcb_f_outx_cts) != 0
	assert (dcb.flags & dcb_f_rts_mask) == dcb_f_rts_handshake
	assert (dcb.flags & dcb_f_outx) == 0
	assert (dcb.flags & dcb_f_inx) == 0
}

fn test_apply_dcb_config_switches_flow_control_cleanly() {
	mut dcb := Dcb{}
	apply_dcb_config(mut dcb, PortConfig{ flow_control: .hardware })
	apply_dcb_config(mut dcb, PortConfig{ flow_control: .software })
	assert (dcb.flags & dcb_f_outx_cts) == 0
	assert (dcb.flags & dcb_f_rts_mask) == dcb_f_rts_enable
	assert (dcb.flags & dcb_f_outx) != 0
	assert (dcb.flags & dcb_f_inx) != 0
}

fn test_apply_dcb_config_clears_parity() {
	mut dcb := Dcb{}
	apply_dcb_config(mut dcb, PortConfig{ parity: .odd })
	assert (dcb.flags & dcb_f_parity) != 0
	apply_dcb_config(mut dcb, PortConfig{ parity: .none })
	assert (dcb.flags & dcb_f_parity) == 0
	assert dcb.parity == u8(0)
}

fn test_build_comm_timeouts() {
	blocking := build_comm_timeouts(0)
	assert blocking.read_interval_timeout == 0
	assert blocking.read_total_timeout_multiplier == 0
	assert blocking.read_total_timeout_constant == 0

	timed := build_comm_timeouts(250 * time.millisecond)
	assert timed.read_interval_timeout == 0xFFFFFFFF
	assert timed.read_total_timeout_multiplier == 0xFFFFFFFF
	assert timed.read_total_timeout_constant == 250
}

fn test_normalize_windows_path() {
	assert normalize_windows_path('COM1') == 'COM1'
	assert normalize_windows_path('COM9') == 'COM9'
	assert normalize_windows_path('COM10') == '\\\\.\\COM10'
	assert normalize_windows_path('com12') == '\\\\.\\com12'
	assert normalize_windows_path('\\\\.\\COM10') == '\\\\.\\COM10'
	assert normalize_windows_path('NUL') == 'NUL'
	assert normalize_windows_path('') == ''
}
