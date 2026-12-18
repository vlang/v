module atomics

// x86 assembly calls the unprefixed symbol. Mach-O exports the C name with an underscore.
$if macos && (amd64 || i386) {
	#flag -Wl,-u,_panicUnaligned,-alias,_panicUnaligned,panicUnaligned
} $else $if prod && (gcc || clang) && (amd64 || i386) {
	#flag -Wl,--undefined=panicUnaligned
}

@[export: 'panicUnaligned']
fn panic_unaligned() {
	panic('unaligned atomic operation')
}
