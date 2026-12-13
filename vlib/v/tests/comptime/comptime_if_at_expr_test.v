module main

$if @MOD == 'main' {
	const c1 = 'main'
} $else {
	const c1 = 'other'
}

$if @OS == 'linux' {
	const os = 'linux'
} $else $if @OS == 'windows' {
	const os = 'windows'
} $else {
	const os = 'other'
}

fn test_comptime_if_at_expr() {
	assert c1 == 'main'

	$if linux {
		assert os == 'linux'
	} $else $if windows {
		assert os == 'windows'
	} $else {
		assert os == 'other'
	}

	dump(@FN)
	$if @FN == 'test_comptime_if_at_expr' {
		assert true
	} $else {
		assert false
	}
}

const arch = $if amd64 {
	'amd64'
} $else $if i386 {
	'i386'
} $else $if arm64 {
	//$else $if aarch64 {'aarch64'}
	'arm64'
} $else $if arm32 {
	'arm32'
} $else $if rv64 {
	'rv64'
} $else $if rv32 {
	'rv32'
} $else $if s390x {
	's390x'
} $else $if ppc64le {
	'ppc64le'
} $else $if loongarch64 {
	'loongarch64'
} $else {
	'unknown'
}

fn test_comptime_target_architecture_is_known() {
	println('arch is ${arch}')
	assert arch != 'unknown'
}

fn test_bitness() {
	mut x := 0
	$if x32 {
		println('system is 32 bit')
		x = 1
	}
	$if x64 {
		println('system is 64 bit')
		x = 2
	}
	assert x > 0
}

fn test_endianness() {
	mut x := 0
	$if little_endian {
		println('system is little endian')
		x = 1
	}
	$if big_endian {
		println('system is big endian')
		x = 2
	}
	assert x > 0
}

// Tests the `$if bsd` family predicate, which should evaluate to true on
// any BSD-family host (macos, freebsd, openbsd, netbsd, dragonfly) and
// false on every other host.  Prior to the fix in
// vlib/v/ast/comptime_valid_idents.v, `$if bsd` was accepted by the parser
// but silently evaluated to false everywhere.

// host_is_bsd returns the runtime truth: whether this build targets a
// BSD-family OS.  Uses the exact-OS predicates, which are independently
// known to work.
fn host_is_bsd() bool {
	$if macos {
		return true
	}
	$if freebsd {
		return true
	}
	$if openbsd {
		return true
	}
	$if netbsd {
		return true
	}
	$if dragonfly {
		return true
	}
	return false
}

// comptime_bsd returns what `$if bsd` resolves to on this host.
fn comptime_bsd() bool {
	$if bsd {
		return true
	}
	return false
}

// comptime_not_bsd returns what `$if !bsd` resolves to on this host.
fn comptime_not_bsd() bool {
	$if !bsd {
		return true
	}
	return false
}

fn test_bsd_matches_exact_bsd_family_targets() {
	assert comptime_bsd() == host_is_bsd()
}

fn test_not_bsd_is_the_inverse_of_bsd() {
	assert comptime_not_bsd() == !comptime_bsd()
}

// An exact-OS predicate implies `bsd` on that OS.  This guards against a
// regression where `$if freebsd` and `$if bsd` could disagree on a FreeBSD
// build (for example if someone changed the is_bsd_target() list but not
// the comptime evaluator, or vice versa).
fn test_exact_bsd_os_implies_bsd() {
	$if macos {
		$if !bsd {
			assert false, '`\$if bsd` should be true on macos'
		}
	}
	$if freebsd {
		$if !bsd {
			assert false, '`\$if bsd` should be true on freebsd'
		}
	}
	$if openbsd {
		$if !bsd {
			assert false, '`\$if bsd` should be true on openbsd'
		}
	}
	$if netbsd {
		$if !bsd {
			assert false, '`\$if bsd` should be true on netbsd'
		}
	}
	$if dragonfly {
		$if !bsd {
			assert false, '`\$if bsd` should be true on dragonfly'
		}
	}
}

// Non-BSD hosts must see `$if bsd` as false.
fn test_non_bsd_os_implies_not_bsd() {
	$if linux {
		$if bsd {
			assert false, '`\$if bsd` should be false on linux'
		}
	}
	$if windows {
		$if bsd {
			assert false, '`\$if bsd` should be false on windows'
		}
	}
	$if solaris {
		$if bsd {
			assert false, '`\$if bsd` should be false on solaris'
		}
	}
	$if haiku {
		$if bsd {
			assert false, '`\$if bsd` should be false on haiku'
		}
	}
}

// `bsd` must compose with other comptime conditions the same as any
// other OS predicate.
fn test_bsd_in_compound_conditions() {
	mut linux_or_bsd := false
	$if linux || bsd {
		linux_or_bsd = true
	}
	// On any supported Unix-like host, at least one of these is true.
	$if linux {
		assert linux_or_bsd
	}
	$if bsd {
		assert linux_or_bsd
	}
	// On Windows, neither should be true.
	$if windows {
		assert !linux_or_bsd
	}

	mut bsd_and_not_windows := false
	$if bsd && !windows {
		bsd_and_not_windows = true
	}
	assert bsd_and_not_windows == comptime_bsd()
}

fn test_comptime_if_glibc() {
	mut x := 1
	mut result := ''
	$if glibc {
		result += '+glibc'
		x = 2
	} $else {
		result += '-glibc'
		x = 3
	}

	$if !glibc {
		result += '+!glibc'
	} $else {
		result += '-!glibc'
	}

	println(result)
	assert result == '+glibc-!glibc' || result == '-glibc+!glibc'
	println('done')
}

fn test_comptime_if_test() {
	mut i := 0
	$if test {
		i++
	}
	$if !test {
		i--
	}
	assert i == 1
}

fn test_comptime_if_parsing_in_combination_with_ordinary_if_1() {
	if true {
		$if debug {
			println('debug')
		}
	} else {
		assert false
	}
	assert true
}

fn test_comptime_if_parsing_in_combination_with_ordinary_if_2() {
	if true {
		if true {
			$if debug {
				println('debug')
			}
		} else {
			assert false
		}
	} else {
		assert false
	}
	assert true
}

fn test_comptime_if_parsing_in_combination_with_ordinary_if_3() {
	println(@LINE)
	$if true {
		println(@LINE)
		$if true {
			println(@LINE)
			$if debug {
				println('debug')
			}
		} $else {
			assert false
		}
	} $else {
		assert false
	}
	assert true
}

$match @MOD {
	'main' {
		const matched_module = 'main'
	}
	$else {
		const matched_module = 'other'
	}
}

$match @OS {
	'linux' {
		const matched_os = 'linux'
	}
	'windows' {
		const matched_os = 'windows'
	}
	$else {
		const matched_os = 'other'
	}
}

fn test_comptime_match_at_expr() {
	assert matched_module == 'main'

	dump(@FN)
	$match @FN {
		'test_comptime_match_at_expr' {
			assert true
		}
		$else {
			assert false
		}
	}

	$if linux {
		assert matched_os == 'linux'
	} $else $if windows {
		assert matched_os == 'windows'
	} $else {
		assert matched_os == 'other'
	}
}
