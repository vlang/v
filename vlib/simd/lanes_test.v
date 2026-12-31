module main

import os
import simd

fn test_lanes_shift_examples() {
	v := simd.u32x4(1, 2, 3, 4)
	assert simd.lanes_shift_left(v, 0).to_array() == [u32(1), 2, 3, 4]!
	assert simd.lanes_shift_left(v, 1).to_array() == [u32(2), 3, 4, 0]!
	assert simd.lanes_shift_left(v, 2).to_array() == [u32(3), 4, 0, 0]!
	assert simd.lanes_shift_left(v, 4).to_array() == [4]u32{}
	assert simd.lanes_shift_left(v, 9).to_array() == [4]u32{}
	assert simd.lanes_shift_left(v, -1).to_array() == [u32(1), 2, 3, 4]!
	assert simd.lanes_shift_right(v, 0).to_array() == [u32(1), 2, 3, 4]!
	assert simd.lanes_shift_right(v, 1).to_array() == [u32(0), 1, 2, 3]!
	assert simd.lanes_shift_right(v, 2).to_array() == [u32(0), 0, 1, 2]!
	assert simd.lanes_shift_right(v, 4).to_array() == [4]u32{}
	assert simd.lanes_shift_right(v, 9).to_array() == [4]u32{}
	assert simd.lanes_shift_right(v, -1).to_array() == [u32(1), 2, 3, 4]!
	assert simd.scan_add(v).to_array() == [u32(1), 3, 6, 10]!
}

fn check_lane_shifts[T](src T) {
	lanes := src.values.len
	zero := src.values[0] - src.values[0]
	for n in [-2, 0, 1, 2, lanes - 1, lanes, lanes + 3] {
		mut left := T{}
		mut right := T{}
		if n <= 0 {
			left = src
			right = src
		} else if n >= lanes {
			for i in 0 .. lanes {
				left.values[i] = zero
				right.values[i] = zero
			}
		} else {
			for i in 0 .. lanes - n {
				left.values[i] = src.values[i + n]
			}
			for i in n .. lanes {
				right.values[i] = src.values[i - n]
			}
		}
		assert simd.lanes_shift_left(src, n).values == left.values, 'left n=${n}'
		assert simd.lanes_shift_right(src, n).values == right.values, 'right n=${n}'
	}
}

fn check_scan_add[T](src T) {
	lanes := src.values.len
	mut expected := src.values
	mut acc := src.values[0] - src.values[0]
	for i in 0 .. lanes {
		acc += src.values[i]
		expected[i] = acc
	}
	assert simd.scan_add(src).values == expected
}

fn test_lanes_shift_all_widths() {
	check_lane_shifts(simd.from_array_i8x8([8]i8{init: i8(index + 1)}))
	check_lane_shifts(simd.from_array_u8x8([8]u8{init: u8(index + 1)}))
	check_lane_shifts(simd.from_array_i8x16([16]i8{init: i8(index + 1)}))
	check_lane_shifts(simd.from_array_u8x16([16]u8{init: u8(index + 1)}))
	check_lane_shifts(simd.from_array_i8x32([32]i8{init: i8(index + 1)}))
	check_lane_shifts(simd.from_array_u8x32([32]u8{init: u8(index + 1)}))
	check_lane_shifts(simd.from_array_i8x64([64]i8{init: i8(index + 1)}))
	check_lane_shifts(simd.from_array_u8x64([64]u8{init: u8(index + 1)}))
	check_lane_shifts(simd.from_array_i16x4([4]i16{init: i16(index + 1)}))
	check_lane_shifts(simd.from_array_u16x4([4]u16{init: u16(index + 1)}))
	check_lane_shifts(simd.from_array_i16x8([8]i16{init: i16(index + 1)}))
	check_lane_shifts(simd.from_array_u16x8([8]u16{init: u16(index + 1)}))
	check_lane_shifts(simd.from_array_i16x16([16]i16{init: i16(index + 1)}))
	check_lane_shifts(simd.from_array_u16x16([16]u16{init: u16(index + 1)}))
	check_lane_shifts(simd.from_array_i16x32([32]i16{init: i16(index + 1)}))
	check_lane_shifts(simd.from_array_u16x32([32]u16{init: u16(index + 1)}))
	check_lane_shifts(simd.from_array_i32x2([2]i32{init: i32(index + 1)}))
	check_lane_shifts(simd.from_array_u32x2([2]u32{init: u32(index + 1)}))
	check_lane_shifts(simd.from_array_i32x4([4]i32{init: i32(index + 1)}))
	check_lane_shifts(simd.from_array_u32x4([4]u32{init: u32(index + 1)}))
	check_lane_shifts(simd.from_array_i32x8([8]i32{init: i32(index + 1)}))
	check_lane_shifts(simd.from_array_u32x8([8]u32{init: u32(index + 1)}))
	check_lane_shifts(simd.from_array_i32x16([16]i32{init: i32(index + 1)}))
	check_lane_shifts(simd.from_array_u32x16([16]u32{init: u32(index + 1)}))
	check_lane_shifts(simd.from_array_i64x2([2]i64{init: i64(index + 1)}))
	check_lane_shifts(simd.from_array_u64x2([2]u64{init: u64(index + 1)}))
	check_lane_shifts(simd.from_array_i64x4([4]i64{init: i64(index + 1)}))
	check_lane_shifts(simd.from_array_u64x4([4]u64{init: u64(index + 1)}))
	check_lane_shifts(simd.from_array_i64x8([8]i64{init: i64(index + 1)}))
	check_lane_shifts(simd.from_array_u64x8([8]u64{init: u64(index + 1)}))
	check_lane_shifts(simd.from_array_f32x2([2]f32{init: f32(index + 1)}))
	check_lane_shifts(simd.from_array_f32x4([4]f32{init: f32(index + 1)}))
	check_lane_shifts(simd.from_array_f32x8([8]f32{init: f32(index + 1)}))
	check_lane_shifts(simd.from_array_f32x16([16]f32{init: f32(index + 1)}))
	check_lane_shifts(simd.from_array_f64x2([2]f64{init: f64(index + 1)}))
	check_lane_shifts(simd.from_array_f64x4([4]f64{init: f64(index + 1)}))
	check_lane_shifts(simd.from_array_f64x8([8]f64{init: f64(index + 1)}))
}

fn test_scan_add_all_widths() {
	check_scan_add(simd.from_array_i8x8([8]i8{init: i8(index + 1)}))
	check_scan_add(simd.from_array_u8x8([8]u8{init: u8(index + 1)}))
	check_scan_add(simd.from_array_i8x16([16]i8{init: 1}))
	check_scan_add(simd.from_array_u8x16([16]u8{init: 1}))
	check_scan_add(simd.from_array_i8x32([32]i8{init: 1}))
	check_scan_add(simd.from_array_u8x32([32]u8{init: 1}))
	check_scan_add(simd.from_array_i8x64([64]i8{init: 1}))
	check_scan_add(simd.from_array_u8x64([64]u8{init: 1}))
	check_scan_add(simd.from_array_i16x4([4]i16{init: i16(index + 1)}))
	check_scan_add(simd.from_array_u16x4([4]u16{init: u16(index + 1)}))
	check_scan_add(simd.from_array_i16x8([8]i16{init: 1}))
	check_scan_add(simd.from_array_u16x8([8]u16{init: 1}))
	check_scan_add(simd.from_array_i16x16([16]i16{init: 1}))
	check_scan_add(simd.from_array_u16x16([16]u16{init: 1}))
	check_scan_add(simd.from_array_i16x32([32]i16{init: 1}))
	check_scan_add(simd.from_array_u16x32([32]u16{init: 1}))
	check_scan_add(simd.from_array_i32x2([2]i32{init: i32(index + 1)}))
	check_scan_add(simd.from_array_u32x2([2]u32{init: u32(index + 1)}))
	check_scan_add(simd.from_array_i32x4([4]i32{init: i32(index + 1)}))
	check_scan_add(simd.from_array_u32x4([4]u32{init: u32(index + 1)}))
	check_scan_add(simd.from_array_i32x8([8]i32{init: 1}))
	check_scan_add(simd.from_array_u32x8([8]u32{init: 1}))
	check_scan_add(simd.from_array_i32x16([16]i32{init: 1}))
	check_scan_add(simd.from_array_u32x16([16]u32{init: 1}))
	check_scan_add(simd.from_array_i64x2([2]i64{init: i64(index + 1)}))
	check_scan_add(simd.from_array_u64x2([2]u64{init: u64(index + 1)}))
	check_scan_add(simd.from_array_i64x4([4]i64{init: i64(index + 1)}))
	check_scan_add(simd.from_array_u64x4([4]u64{init: u64(index + 1)}))
	check_scan_add(simd.from_array_i64x8([8]i64{init: 1}))
	check_scan_add(simd.from_array_u64x8([8]u64{init: 1}))
	check_scan_add(simd.from_array_f32x2([2]f32{init: f32(index + 1)}))
	check_scan_add(simd.from_array_f32x4([4]f32{init: f32(index + 1)}))
	check_scan_add(simd.from_array_f32x8([8]f32{init: f32(index + 1)}))
	check_scan_add(simd.from_array_f32x16([16]f32{init: f32(index + 1)}))
	check_scan_add(simd.from_array_f64x2([2]f64{init: f64(index + 1)}))
	check_scan_add(simd.from_array_f64x4([4]f64{init: f64(index + 1)}))
	check_scan_add(simd.from_array_f64x8([8]f64{init: f64(index + 1)}))
}

fn test_lanes_shift_masks() {
	m := simd.from_array_mask8x16([16]bool{init: index >= 8})
	assert simd.lanes_shift_left(m, 8).to_array() == [16]bool{init: index < 8}
	assert simd.lanes_shift_right(m, 8).to_array() == [16]bool{}
	assert simd.lanes_shift_left(m, 0).to_array() == m.to_array()
	assert simd.lanes_shift_right(m, 16).to_array() == [16]bool{}
}

fn test_scan_add_overflow_wraparound() {
	// All-ones lanes wrap after the first few additions.
	assert simd.scan_add(simd.splat_u8x16(0xff)).to_array() == [16]u8{init: u8(0) - u8(index + 1)}
	assert simd.scan_add(simd.splat_u16x8(0xffff)).to_array() == [8]u16{init: u16(0) - u16(index + 1)}
	assert simd.scan_add(simd.splat_u32x4(0xffff_ffff)).to_array() == [
		u32(0xffff_ffff),
		0xffff_fffe,
		0xffff_fffd,
		0xffff_fffc,
	]!
	assert simd.scan_add(simd.splat_u64x2(max_u64)).to_array() == [max_u64, max_u64 - 1]!
	// Signed wraparound uses the same two's-complement truncation.
	assert simd.scan_add(simd.i32x4(max_i32, 1, 2, 3)).to_array() == [max_i32, min_i32, min_i32 + 2,
		min_i32 + 5]!
	assert simd.scan_add(simd.i8x8(-1, -1, -1, -1, -1, -1, -1, -1)).to_array() == [8]i8{init: -i8(index + 1)}
	assert simd.scan_add(simd.i16x4(min_i16, 1, 1, 1)).to_array() == [min_i16, min_i16 + 1,
		min_i16 + 2, min_i16 + 3]!
	assert simd.scan_add(simd.i64x2(max_i64, 1)).to_array() == [max_i64, min_i64]!
}

fn test_scan_add_adds_floats_in_lane_order() {
	// 1 is lost when it is added to 1e8, so any other order of addition gives different lanes.
	v := simd.f32x8(1e8, 1, 1, -1e8, 1, 1, 1e8, 1)
	assert simd.scan_add(v).to_array() == [f32(1e8), 1e8, 1e8, 0, 1, 2, 1e8, 1e8]!
	assert simd.scan_add(v)[7] == v.sum()
	tenths := simd.splat_f64x8(0.1)
	assert simd.scan_add(tenths)[7] == tenths.sum()
}

fn test_scan_add_rejects_masks() {
	dir := os.join_path(os.vtmp_dir(), 'simd_scan_add_mask_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	file := os.join_path(dir, 'scan_add_mask.v')
	os.write_file(file, 'import simd

fn main() {
	println(simd.scan_add(simd.splat_mask32x4(true)).to_array())
}
')!
	res := os.exec([@VEXE, '-o', os.join_path(dir, 'scan_add_mask'), file])
	assert res.exit_code != 0
	assert res.output.contains('simd.scan_add(): masks have no lane sums, use a numeric vector'), res.output
}
