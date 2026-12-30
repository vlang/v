import os

const program = 'import math.bits
import net.mbedtls as _
import rand

#include "bignum_core.h"

fn C.mbedtls_mpi_core_mla(d &u64, d_len usize, s &u64, s_len usize, b u64) u64

// numbers with many carries: whole runs of ones, and single limbs of zeros or ones
fn limbs(n int, ones bool) []u64 {
	mut a := []u64{len: n}
	for mut x in a {
		x = if ones || rand.intn(4) or { 0 } == 0 {
			max_u64
		} else if rand.intn(4) or { 0 } == 0 {
			u64(0)
		} else {
			rand.u64()
		}
	}
	return a
}

// d += s * b, returns the carry
fn mla(mut d []u64, s []u64, b u64) u64 {
	mut carry := u64(0)
	for i in 0 .. d.len {
		x := if i < s.len { s[i] } else { u64(0) }
		hi, lo := bits.mul_add_64(x, b, carry)
		sum, c := bits.add_64(lo, d[i], 0)
		d[i] = sum
		carry = hi + c
	}
	return carry
}

fn main() {
	rand.seed([u32(1), 2])
	for n in 0 .. 40_000 {
		ones := n % 16 == 0
		s := limbs(n % 35, ones)
		mut got := limbs(s.len + n % 3, ones)
		mut want := got.clone()
		b := limbs(1, ones)[0]
		carry := C.mbedtls_mpi_core_mla(got.data, usize(got.len), s.data, usize(s.len), b)
		assert carry == mla(mut want, s, b)
		assert got == want
	}
	println(\'ok\')
}
'

fn build_and_run(dir string, name string, cflags string) os.Result {
	source := os.join_path(dir, '${name}.v')
	exe := os.join_path(dir, name)
	os.write_file(source, program) or { panic(err) }
	result := os.exec([@VEXE, '-cc', 'cc', '-cflags', cflags, '-o', exe, source])
	return if result.exit_code == 0 { os.exec([exe]) } else { result }
}

// The multiplication loop of mbedtls has its own version for CPUs with ADX and BMI2. It is
// chosen when the C compiler may use both, like with `-cflags -march=native`.
fn test_bignum_multiply_accumulate() {
	$if !x64 {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'mbedtls_bignum_mla_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	mut jobs := [spawn build_and_run(dir, 'plain', '-O2')]
	cpu := os.read_file('/proc/cpuinfo') or { '' }
	if cpu.contains(' adx ') && cpu.contains(' bmi2 ') {
		jobs << spawn build_and_run(dir, 'adx', '-O2 -madx -mbmi2')
	}
	for job in jobs {
		result := job.wait()
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'ok'
	}
}
