module serial

import os
import time

fn test_default_config_values() {
	config := PortConfig{}
	assert config.baud_rate == 9600
	assert config.data_bits == 8
	assert config.parity == .none
	assert config.stop_bits == .one
	assert config.flow_control == .none
	assert config.read_timeout == time.Duration(0)
}

fn test_validate_config_accepts_valid_values() {
	for bits in [5, 6, 7, 8] {
		validate_config(PortConfig{ data_bits: bits })!
	}
	validate_config(PortConfig{ baud_rate: 1 })!
	validate_config(PortConfig{ baud_rate: 115200 })!
}

fn test_validate_config_rejects_unsupported_data_bits() {
	for bits in [0, 4, 9, 16] {
		mut msg := ''
		validate_config(PortConfig{ data_bits: bits }) or { msg = err.msg() }
		assert msg.contains('data_bits'), 'data_bits ${bits} should be rejected'
	}
}

fn test_validate_config_rejects_non_positive_baud_rate() {
	for baud in [0, -1, -9600] {
		mut msg := ''
		validate_config(PortConfig{ baud_rate: baud }) or { msg = err.msg() }
		assert msg.contains('baud_rate'), 'baud_rate ${baud} should be rejected'
	}
}

fn test_duration_to_millis() {
	assert duration_to_millis(0) == 0
	assert duration_to_millis(time.microsecond) == 1
	assert duration_to_millis(100 * time.millisecond + time.microsecond) == 101
	assert duration_to_millis(60 * 24 * time.hour) == 0xfffffffe
	assert duration_to_millis(-1 * time.millisecond) == 0
	assert duration_to_millis(1 * time.millisecond) == 1
	assert duration_to_millis(1500 * time.millisecond) == 1500
	assert duration_to_millis(3 * time.second) == 3000
}

fn test_duration_to_deciseconds() {
	assert duration_to_deciseconds(0) == 0
	assert duration_to_deciseconds(time.microsecond) == 1
	assert duration_to_deciseconds(100 * time.millisecond + time.microsecond) == 2
	assert duration_to_deciseconds(1 * time.millisecond) == 1
	assert duration_to_deciseconds(100 * time.millisecond) == 1
	assert duration_to_deciseconds(101 * time.millisecond) == 2
	assert duration_to_deciseconds(25 * time.second) == 250
	assert duration_to_deciseconds(30 * time.second) == 255
}

fn test_open_rejects_invalid_config_before_touching_the_port() {
	path := os.join_path(os.temp_dir(), 'v_serial_never_opened')
	if _ := open(path, PortConfig{ data_bits: 9 }) {
		assert false, 'open should reject data_bits 9'
	} else {
		assert err.msg().contains('data_bits')
	}
	if _ := open(path, PortConfig{ baud_rate: -1 }) {
		assert false, 'open should reject a negative baud rate'
	} else {
		assert err.msg().contains('baud_rate')
	}
}

fn test_open_accepts_inline_params() {
	path := os.join_path(os.temp_dir(), 'v_serial_never_opened')
	if _ := open(path) {
		assert false, 'open should fail for a nonexistent port'
	} else {
		assert err.msg().len > 0
	}
	if _ := open(path, read_timeout: 10 * time.millisecond) {
		assert false, 'open should fail for a nonexistent port'
	} else {
		assert err.msg().len > 0
	}
}

fn test_open_fails_for_a_nonexistent_port() {
	path := os.join_path(os.temp_dir(), 'v_serial_port_that_does_not_exist')
	os.rm(path) or {}
	if _ := open(path, PortConfig{}) {
		assert false, 'open should fail for a nonexistent port'
	} else {
		assert err.msg().len > 0
	}
}

fn test_open_fails_for_a_regular_file() ! {
	path := os.join_path(os.temp_dir(), 'v_serial_regular_file.txt')
	os.write_file(path, 'not a serial port')!
	if _ := open(path, PortConfig{}) {
		assert false, 'open should fail for a regular file'
	} else {
		assert err.msg().len > 0
	}
	// A failed open must release the handle, or this fails on Windows.
	os.rm(path)!
}
