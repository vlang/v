module types

import os
import time
import v.parser
import v.pref

struct DeprecationDiagnostics {
mut:
	errors   []string
	warnings []string
	notices  []string
}

fn deprecation_diagnostics(after string) DeprecationDiagnostics {
	path := os.join_path(os.vtmp_dir(), 'v_deprecation_window_${os.getpid()}.v')
	os.write_file(path, "@[deprecated: 'use new_fn() instead']
@[deprecated_after: '${after}']
fn old_fn() {}

fn main() {
	old_fn()
}
") or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	mut diagnostics := DeprecationDiagnostics{}
	for err in tc.errors {
		if err.msg.contains('has been deprecated') {
			diagnostics.errors << err.msg
		}
	}
	for notice in tc.notices {
		if !notice.msg.contains('deprecated') {
			continue
		}
		if notice.severity == 'warning:' {
			diagnostics.warnings << notice.msg
		} else {
			diagnostics.notices << notice.msg
		}
	}
	return diagnostics
}

fn test_deprecated_after_warns_during_the_first_180_days() {
	after := time.now().add_days(-30).ymmdd()
	diagnostics := deprecation_diagnostics(after)
	assert diagnostics.errors.len == 0, diagnostics.errors.str()
	assert diagnostics.warnings.len == 1, diagnostics.warnings.str()
	assert diagnostics.warnings[0].contains('has been deprecated since ${after}'), diagnostics.warnings[0]
	assert diagnostics.warnings[0].contains('it will be an error after'), diagnostics.warnings[0]
}

fn test_deprecated_after_errors_after_180_days() {
	after := time.now().add_days(-181).ymmdd()
	diagnostics := deprecation_diagnostics(after)
	assert diagnostics.warnings.len == 0, diagnostics.warnings.str()
	assert diagnostics.errors.len == 1, diagnostics.errors.str()
	assert diagnostics.errors[0].contains('has been deprecated since ${after}'), diagnostics.errors[0]
}

fn test_deprecated_after_future_date_is_a_notice() {
	after := time.now().add_days(30).ymmdd()
	diagnostics := deprecation_diagnostics(after)
	assert diagnostics.errors.len == 0, diagnostics.errors.str()
	assert diagnostics.warnings.len == 0, diagnostics.warnings.str()
	assert diagnostics.notices.len == 1, diagnostics.notices.str()
	assert diagnostics.notices[0].contains('will be deprecated after ${after}'), diagnostics.notices[0]
}

fn test_deprecation_message_kind() {
	for attr in ['deprecated', "deprecated: '5'", "deprecated(msg: '5')", 'deprecated: 5',
		'deprecated(5)', 'deprecated(msg: 5)', 'deprecated: true'] {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('deprecated_message.v', 'module main
@[${attr}]
fn old_fn() {}
fn main() {
	old_fn()
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.collect(a)
		tc.check_semantics()
		if attr == 'deprecated' || attr.contains("'5'") {
			assert tc.errors.len == 0, '${attr}: ${tc.errors}'
		} else {
			assert tc.errors.len == 1, '${attr}: ${tc.errors}'
			assert tc.errors[0].msg == '`@[deprecated]` message must be a string literal'
		}
	}
}
