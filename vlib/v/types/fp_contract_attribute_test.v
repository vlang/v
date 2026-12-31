module types

import os
import v.parser
import v.pref

fn fp_contract_attribute_diagnostics(index int, source string) []string {
	path := os.join_path(os.vtmp_dir(), 'fp_contract_attribute_${os.getpid()}_${index}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	mut messages := p.diagnostics.map(it.message)
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	for err in tc.errors {
		messages << err.msg
	}
	return messages
}

fn test_fp_contract_accepts_functions_methods_generics_and_modules() {
	sources := [
		'module main
@[fp_contract: off]
fn plain() {}
fn main() { plain() }',
		'module main
@[fp_contract: on]
fn enabled() {}
fn main() { enabled() }',
		'module main
@[fp_contract: fast]
fn contracted() {}
fn main() { contracted() }',
		"module main\n@[fp_contract('off')]\nfn call_style() {}\nfn main() { call_style() }",
		"module main\n@[fp_contract: 'fast']\nfn quoted_fast() {}\nfn main() { quoted_fast() }",
		'module main
struct Worker {}
@[fp_contract: off]
fn (w Worker) run() {}
fn main() { Worker{}.run() }',
		'module main
@[fp_contract: off]
fn identity[T](x T) T { return x }
fn main() { assert identity(42) == 42 }',
		'@[fp_contract: off]
module main
fn main() {}',
		'@[fp_contract: on]
module main
@[fp_contract: off]
fn strict() {}
fn main() { strict() }',
		'@[fp_contract: fast]
module main
fn main() {}',
	]
	for index, source in sources {
		messages := fp_contract_attribute_diagnostics(index, source)
		assert messages.len == 0, '${index}: ${messages}'
	}
}

fn test_fp_contract_rejects_invalid_values() {
	values := ['relaxed', 'true', 'OFF', '']
	for index, value in values {
		suffix := if value.len > 0 { ': ${value}' } else { '' }
		source := 'module main\n@[fp_contract${suffix}]\nfn ignored() {}\nfn main() {}'
		messages := fp_contract_attribute_diagnostics(index + 10, source)
		assert 'attribute `fp_contract` expects `off`, `on` or `fast`' in messages, messages.str()
	}
	for index, value in ['relaxed', ''] {
		suffix := if value.len > 0 { ': ${value}' } else { '' }
		source := '@[fp_contract${suffix}]\nmodule main\nfn main() {}'
		messages := fp_contract_attribute_diagnostics(index + 30, source)
		assert messages.any(it.starts_with('unsupported module fp_contract setting')), messages.str()
	}
}

fn test_fp_contract_rejects_non_function_non_module_targets() {
	sources := [
		'module main
@[fp_contract: off]
struct Worker { value int }
fn main() {}',
		'module main
struct Worker {
@[fp_contract: off]
value int
}
fn main() {}',
		'module main
@[fp_contract: off]
enum State { ready }
fn main() {}',
		'module main
enum State {
@[fp_contract: off]
ready
}
fn main() {}',
		'module main
@[fp_contract: off]
type Number = int
fn main() {}',
		'module main
@[fp_contract: off]
const answer = 42
fn main() {}',
	]
	for index, source in sources {
		messages := fp_contract_attribute_diagnostics(index + 40, source)
		assert 'attribute `fp_contract` can only be applied to functions and modules' in messages, messages.str()
	}
}
