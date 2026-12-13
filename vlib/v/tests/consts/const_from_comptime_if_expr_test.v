import os
import term

const color = $if windows {
	term.bright_cyan('WINDOWS')
} $else {
	term.bright_green('UNIX')
}

fn test_const_from_comptime_if_expr() {
	salutation := 'hello'
	val := match salutation {
		'hello' { color + ' some text' }
		'goodbyte' { color + ' some other text' }
		else { 'invalid' }
	}

	println(val)
	assert true
}

const bin = $if linux {
	os.join_path(@VMODROOT, 'bin_linux_64')
} $else $if macos {
	os.join_path(@VMODROOT, 'bin_macos')
} $else {
	''
}

fn test_const_from_multi_branches_of_if_expr() {
	println('Hello')
	assert true
}
