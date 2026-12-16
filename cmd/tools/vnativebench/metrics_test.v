module vnativebench

fn test_parse_size_output() {
	text := [
		'   text\t   data\t    bss\t    dec\t    hex\tfilename',
		'   1234\t    567\t    890\t   2691\t    a83\thello',
		'    100\t      0\t      0\t    100\t     64\thello.o',
		'     42\t      1\t      2\t     45\t     2d\tmy app.exe',
	].join('\n')
	measurements := parse_size_output(text)
	assert measurements.len == 3
	assert measurements[0].kind == MetricKind.code_size
	assert measurements[0].value == 1234.0
	assert measurements[0].unit == 'bytes'
	assert measurements[0].source == 'size:hello'
	assert measurements[0].simulated == false
	assert measurements[1].value == 100.0
	assert measurements[1].source == 'size:hello.o'
	assert measurements[2].value == 42.0
	assert measurements[2].source == 'size:my app.exe'
}

fn test_parse_objdump_sections() {
	text := [
		'Sections:',
		'Idx Name          Size      VMA               LMA               File off  Algn',
		'  0 .text         00000123  0000000000401000  0000000000401000  00001000  2**4',
		'                  CONTENTS, ALLOC, LOAD, READONLY, CODE',
		'  1 .data         00000045  0000000000402000  0000000000402000  00002000  2**2',
		'                  CONTENTS, ALLOC, LOAD, DATA',
		'  2 .bss          00000000  0000000000403000  0000000000403000  00003000  2**2',
		'  3 .rodata       00000010  0000000000404000  0000000000404000  00004000  2**0',
		'  4 .text.foo     00000020  0000000000405000  0000000000405000  00005000  2**0',
		'  5 .init         00000018  0000000000406000  0000000000406000  00006000  2**0',
		'  6 .fini         0000000e  0000000000407000  0000000000407000  00007000  2**0',
		'  7 .init_array   00000008  0000000000408000  0000000000408000  00008000  2**3',
		'  8 .debug_info   00001000  0000000000000000  0000000000000000  00009000  2**0',
		'  9 __text        00000040  0000000000010000  0000000000010000  0000a000  2**2',
	].join('\n')
	measurements := parse_objdump_sections(text)
	// Five code sections plus the total.
	assert measurements.len == 6
	assert measurements[0].source == 'objdump:.text'
	assert measurements[0].value == 291.0 // 0x123
	assert measurements[0].kind == MetricKind.code_size
	assert measurements[0].unit == 'bytes'
	assert measurements[1].source == 'objdump:.text.foo'
	assert measurements[1].value == 32.0 // 0x20
	assert measurements[2].source == 'objdump:.init'
	assert measurements[2].value == 24.0 // 0x18
	assert measurements[3].source == 'objdump:.fini'
	assert measurements[3].value == 14.0 // 0xe
	assert measurements[4].source == 'objdump:__text'
	assert measurements[4].value == 64.0 // 0x40
	assert measurements[5].source == 'objdump:total'
	assert measurements[5].value == 425.0 // 291 + 32 + 24 + 14 + 64
	for measurement in measurements {
		assert !measurement.source.contains('.data')
		assert !measurement.source.contains('.bss')
		assert !measurement.source.contains('.rodata')
		assert !measurement.source.contains('.debug')
		assert !measurement.source.contains('.init_array')
	}
}

fn test_parse_perf_stat_csv() {
	text := [
		'1000,,cycles,100,100,100',
		'2500,instructions,100,100,100',
		'90,,cache-misses,100,100,100',
		'12,branch-misses,100,100,100',
		'<not counted>,,cycles,100,100,100',
		'42,,task-clock,100,100,100',
	].join('\n')
	measurements := parse_perf_stat_csv(text)
	assert measurements.len == 5
	assert measurements[0].kind == MetricKind.time
	assert measurements[0].value == 1000.0
	assert measurements[0].unit == 'cycles'
	assert measurements[0].source == 'perf:cycles'
	assert measurements[1].kind == MetricKind.instructions
	assert measurements[1].value == 2500.0
	assert measurements[1].source == 'perf:instructions'
	assert measurements[2].kind == MetricKind.cache_misses
	assert measurements[2].value == 90.0
	assert measurements[2].source == 'perf:cache-misses'
	assert measurements[3].kind == MetricKind.branch_misses
	assert measurements[3].value == 12.0
	assert measurements[3].source == 'perf:branch-misses'
	assert measurements[4].kind == MetricKind.ipc
	assert measurements[4].value == 2.5 // 2500 / 1000
	assert measurements[4].source == 'perf:derived'
	assert measurements[4].simulated == false
}

fn test_parse_perf_stat_csv_no_ipc_without_cycles() {
	text := ['0,,cycles,100,100,100', '2500,,instructions,100,100,100'].join('\n')
	measurements := parse_perf_stat_csv(text)
	assert measurements.len == 2
	assert measurements[0].value == 0.0
	assert measurements[1].kind == MetricKind.instructions
}

fn test_parse_cachegrind_summary() {
	text := [
		'I   refs:      1,234,567',
		'I1  misses:        2,000',
		'LLi misses:        1,500',
		'I1  miss rate:      0.16%',
		'D   refs:        500,000',
		'D1  misses:       12,345',
		'LLd misses:        6,700',
		'D1  miss rate:      2.5%',
		'LL misses:         6,789',
		'Branches:        100,000',
		'Mispredicts:       4,321',
		'Mispred rate:       4.3%',
	].join('\n')
	measurements := parse_cachegrind_summary(text)
	assert measurements.len == 4
	assert measurements[0].kind == MetricKind.instructions
	assert measurements[0].value == 1234567.0
	assert measurements[0].source == 'cachegrind'
	assert measurements[0].simulated == true
	assert measurements[1].kind == MetricKind.cache_misses
	assert measurements[1].value == 12345.0
	assert measurements[2].kind == MetricKind.cache_misses
	assert measurements[2].value == 6789.0
	assert measurements[3].kind == MetricKind.branch_misses
	assert measurements[3].value == 4321.0
}

fn test_parse_cachegrind_summary_with_valgrind_prefix() {
	text := [
		'==12345== I   refs:      1,234,567',
		'==12345== D1  misses:       12,345',
		'==12345== LL misses:         6,789',
		'==12345== Mispredicts:       4,321',
	].join('\n')
	measurements := parse_cachegrind_summary(text)
	assert measurements.len == 4
	assert measurements[0].value == 1234567.0
	assert measurements[1].value == 12345.0
	assert measurements[2].value == 6789.0
	assert measurements[3].value == 4321.0
}

fn test_parse_callgrind_summary() {
	text := [
		'  12,345  ( 10.0%)  some_function',
		'123,456,789  PROGRAM TOTALS',
	].join('\n')
	measurements := parse_callgrind_summary(text)
	assert measurements.len == 1
	assert measurements[0].kind == MetricKind.instructions
	assert measurements[0].value == 123456789.0
	assert measurements[0].unit == 'count'
	assert measurements[0].source == 'callgrind'
	assert measurements[0].simulated == true
}

fn test_parsers_return_empty_for_empty_input() {
	assert parse_size_output('').len == 0
	assert parse_objdump_sections('').len == 0
	assert parse_perf_stat_csv('').len == 0
	assert parse_cachegrind_summary('').len == 0
	assert parse_callgrind_summary('').len == 0
}

fn test_parsers_survive_garbage() {
	garbage := ['not a metric at all', '\t\t', 'hello, world', ':::', ',,,',
		'ffffffffffffffffffffffffffffffff', 'PROGRAM TOTALS'].join('\n')
	assert parse_size_output(garbage).len == 0
	assert parse_objdump_sections(garbage).len == 0
	assert parse_perf_stat_csv(garbage).len == 0
	assert parse_cachegrind_summary(garbage).len == 0
	assert parse_callgrind_summary(garbage).len == 0
}

fn test_detect_tool_availability_never_panics() {
	availability := detect_tool_availability()
	// Which tools are installed varies by host, so only the shape is asserted.
	flags := [
		availability.valgrind,
		availability.perf,
		availability.size,
		availability.objdump,
		availability.bloaty,
		availability.llvm_mca,
	]
	assert flags.len == 6
	available := flags.filter(it)
	assert available.len <= flags.len
}
