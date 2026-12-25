module types

import time
import v.parser
import v.pref

struct DeprecationDiagnostics {
	errors  []TypeError
	notices []TypeError
}

fn deprecation_diagnostics(source string, warns_are_errors bool) DeprecationDiagnostics {
	path := 'deprecation_diagnostics.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.warns_are_errors = warns_are_errors
	tc.collect(a)
	tc.diagnostic_files[path] = true
	tc.check_semantics()
	return DeprecationDiagnostics{
		errors:  tc.errors.clone()
		notices: tc.notices.clone()
	}
}

fn deprecated_fn_source(after string) string {
	return "@[deprecated: 'use new_fn() instead']
@[deprecated_after: '${after}']
fn old_fn() {}

fn main() {
	old_fn()
}
"
}

fn date_days_from_today(days int) string {
	return time.now().add_days(days).strftime('%Y-%m-%d')
}

fn grace_deadline(after string) string {
	return time.parse_iso8601(after) or { panic(err) }.add_days(180).ymmdd()
}

fn test_deprecated_after_warns_during_the_grace_period() {
	after := date_days_from_today(-10)
	diag := deprecation_diagnostics(deprecated_fn_source(after), false)
	assert diag.errors.len == 0, diag.errors.str()
	assert diag.notices.len == 1, diag.notices.str()
	assert diag.notices[0].severity == 'warning:'
	assert diag.notices[0].msg.contains('has been deprecated since ${after}'), diag.notices[0].msg
	assert diag.notices[0].msg.contains('will be an error after ${grace_deadline(after)}'), diag.notices[0].msg
}

fn test_deprecated_after_is_an_error_after_the_grace_period() {
	after := date_days_from_today(-200)
	diag := deprecation_diagnostics(deprecated_fn_source(after), false)
	assert diag.notices.len == 0, diag.notices.str()
	assert diag.errors.len == 1, diag.errors.str()
	assert diag.errors[0].msg.contains('has been deprecated since ${after}'), diag.errors[0].msg
}

fn test_deprecated_after_grace_period_warning_is_an_error_in_prod() {
	after := date_days_from_today(-10)
	diag := deprecation_diagnostics(deprecated_fn_source(after), true)
	assert diag.notices.len == 0, diag.notices.str()
	assert diag.errors.len == 1, diag.errors.str()
	assert diag.errors[0].severity == 'error:'
	assert diag.errors[0].msg.contains('has been deprecated since ${after}'), diag.errors[0].msg
	assert diag.errors[0].msg.contains('will be an error after ${grace_deadline(after)}'), diag.errors[0].msg
}
