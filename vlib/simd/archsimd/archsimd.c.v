module archsimd

#flag -I @VEXEROOT/vlib/simd/archsimd
#include "archsimd.h"

fn C.v_archsimd_has_avx() int
fn C.v_archsimd_has_avx2() int
fn C.v_archsimd_has_avx512() int

fn native_x86_has_avx() bool {
	$if amd64 {
		return C.v_archsimd_has_avx() != 0
	} $else {
		return false
	}
}

fn native_x86_has_avx2() bool {
	$if amd64 {
		return C.v_archsimd_has_avx2() != 0
	} $else {
		return false
	}
}

fn native_x86_has_avx512() bool {
	$if amd64 {
		return C.v_archsimd_has_avx512() != 0
	} $else {
		return false
	}
}
