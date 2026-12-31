import os

// A value is not moved to the heap if the result only copies its text.
const autofree_return_new_text_source = "struct Token {
	text string
	line int
}

struct Parser {
mut:
	tokens []Token
	pos    int
}

struct Failure {
	parser &Parser = unsafe { nil }
	text   string
}

fn (p &Parser) peek() &Token {
	return unsafe { &p.tokens[p.pos] }
}

fn (p &Parser) itself() &Parser {
	return unsafe { p }
}

fn (p Parser) joined() string {
	token := p.peek()
	return 'line \${token.line}: \${token.text}'
}

fn (p Parser) copied() string {
	token := p.peek()
	return token.text.clone()
}

fn (p &Parser) local() string {
	own := Token{'local', p.pos}
	token := unsafe { &own }
	return 'at \${token.line} \${token.text}'
}

// These results keep an address of the receiver, so it must stay valid.
fn (p Parser) kept() &Parser {
	other := p.itself()
	return other
}

fn (p Parser) failure() Failure {
	other := p.itself()
	return Failure{
		parser: other
		text:   'at \${other.pos}: \${other.tokens.len}'
	}
}

fn parser() Parser {
	return Parser{
		tokens: [Token{'a'.repeat(3), 7}, Token{'b', 8}]
	}
}

fn use_joined(p &Parser) {
	text := p.joined()
	assert text == 'line 7: aaa'
}

fn use_copied(p &Parser) {
	text := p.copied()
	assert text == 'aaa'
}

fn use_local(p &Parser) {
	text := p.local()
	assert text == 'at 0 local'
}

fn use_direct(p &Parser) {
	text := 'is \${p.peek().text}'
	assert text == 'is aaa'
}

fn stack_use(n int) int {
	mut numbers := [64]int{}
	for i in 0 .. 64 {
		numbers[i] = n + i
	}
	return numbers[63]
}

fn main() {
	p := parser()
	eprintln('BEGIN joined')
	use_joined(&p)
	eprintln('END joined')
	eprintln('BEGIN copied')
	use_copied(&p)
	eprintln('END copied')
	eprintln('BEGIN local')
	use_local(&p)
	eprintln('END local')
	eprintln('BEGIN direct')
	use_direct(&p)
	eprintln('END direct')
	kept := p.kept()
	failure := p.failure()
	assert stack_use(1000) == 1063
	assert kept.tokens.len == 2 && kept.pos == 0
	assert failure.parser.tokens.len == 2 && failure.text == 'at 0: 2'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_return_new_text() {
	root := os.join_path(os.vtmp_dir(), 'autofree_return_new_text_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_return_new_text_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['joined', 'copied', 'local', 'direct'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
