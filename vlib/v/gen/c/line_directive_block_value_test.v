import os
import v.cmdexec

const block_value_root = os.join_path(os.vtmp_dir(), 'line_directive_block_value_${os.getpid()}')

// The value of `unsafe { m[1] }` follows several lowered C statements without V positions.
const block_value_source = 'struct Big {
	values [64]int
}

fn read_unsafe(m map[int]Big) Big {
	value := unsafe { m[1] }
	return value
}

fn later(m map[int]Big) Big {
	value := m[1] or { Big{} }
	return value
}

fn main() {
	m := map[int]Big{}
	println(read_unsafe(m).values[0] + later(m).values[0])
}
'

fn testsuite_end() {
	os.rmdir_all(block_value_root) or {}
}

// c_line_positions maps each line of a C file to the V line that its `#line`
// directives give it, as the C preprocessor counts them (0 without a V line).
fn c_line_positions(c_source string, v_file string) []int {
	mut positions := []int{}
	mut current := 0
	for line in c_source.split_into_lines() {
		if line.starts_with('#line ') {
			fields := line.fields()
			current = if fields.len >= 3 && fields[2].trim('"').ends_with(v_file) {
				fields[1].int() - 1
			} else {
				0
			}
			positions << 0
			continue
		}
		if current > 0 {
			current++
		}
		positions << current
	}
	return positions
}

fn test_statement_expression_values_keep_their_statement_line() {
	os.mkdir_all(block_value_root)!
	source := os.join_path(block_value_root, 'block_value.v')
	output := os.join_path(block_value_root, 'block_value.c')
	os.write_file(source, block_value_source)!
	// `-race` supports Linux, macOS, FreeBSD/amd64 and NetBSD/amd64 hosts, not Windows.
	flags := $if windows { ['-g'] } $else { ['-g', '-race'] }
	for flag in flags {
		res := cmdexec.run(@VEXE, [flag, '-nocache', '-o', output, source])
		assert res.exit_code == 0, res.output
		c_source := os.read_file(output)!
		lines := c_source.split_into_lines()
		positions := c_line_positions(c_source, 'block_value.v')
		start := lines.index('main__Big read_unsafe(map m) {')
		assert start >= 0, c_source
		mut checked := 0
		for i in start + 1 .. lines.len {
			if lines[i] == '}' {
				break
			}
			if lines[i].starts_with('#') {
				continue
			}
			// The whole body of `read_unsafe` is on V lines 5 to 8.
			assert positions[i] in [5, 6, 7, 8], '${flag}: `${lines[i]}` is on V line ${positions[i]}'
			checked++
		}
		assert checked > 0
	}
}
