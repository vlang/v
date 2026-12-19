@[has_globals]
module errors

import os
import v.token

__global agent_errors_enabled = false

// set_agent_errors selects the agent-optimized form of the compiler diagnostics
// (`-agent-errors`). It implies JSON output, since the agent form is structured.
pub fn set_agent_errors(enabled bool) {
	agent_errors_enabled = enabled
	if enabled {
		set_json_output(true)
	}
}

// agent_errors reports whether the agent-optimized diagnostics are enabled.
pub fn agent_errors() bool {
	return agent_errors_enabled
}

// agent_error_code maps a diagnostic to a stable machine-readable code.
pub fn agent_error_code(kind string, message string) string {
	low := message.to_lower()
	if low.contains('undefined variable') {
		return 'E_CHECK_UNDEFINED_VAR'
	}
	if low.contains('undefined function') || low.contains('undefined ident') {
		return 'E_CHECK_UNDEFINED_IDENT'
	}
	if low.contains('unknown type') {
		return 'E_CHECK_UNKNOWN_TYPE'
	}
	if low.contains('mismatched types') || low.contains('cannot use') {
		return 'E_CHECK_TYPE_MISMATCH'
	}
	if low.starts_with('expected type') || low.starts_with('expected a type') {
		return 'E_PARSER_EXPECTED_TYPE'
	}
	if low.starts_with('expected ') {
		return 'E_PARSER_EXPECTED'
	}
	if low.starts_with('unused ') || low.contains(' is imported but never used') {
		return 'E_CHECK_UNUSED'
	}
	// A stable fallback so every diagnostic still carries a code.
	label := kind.trim_right(':').trim_space().to_upper()
	if label == 'WARNING' {
		return 'E_WARNING'
	}
	if label == 'NOTICE' {
		return 'E_NOTICE'
	}
	return 'E_ERROR'
}

// agent_context_snippet returns the offending source line for a diagnostic.
pub fn agent_context_snippet(file &token.File, pos token.Pos) string {
	if !pos.is_valid() {
		return ''
	}
	// The reported location uses logical positions (which honour #line), but the
	// source read here is the physical file, so its line must be physical too.
	start := file.position(pos)
	if start.line < 1 {
		return ''
	}
	source := os.read_file(file.name) or { return '' }
	lines := source.split_into_lines()
	if start.line - 1 >= lines.len {
		return ''
	}
	return lines[start.line - 1].trim_right('\r')
}

// AgentCodeInfo documents one stable agent diagnostic code.
pub struct AgentCodeInfo {
pub:
	code        string
	explanation string
	fix         string
}

// agent_code_infos is the catalogue of documented diagnostic codes.
pub const agent_code_infos = [
	AgentCodeInfo{
		code:        'E_CHECK_UNDEFINED_VAR'
		explanation: 'V requires every variable to be declared before it is used. An identifier that resolves to no declaration in scope is an error.'
		fix:         'Declare the variable before use, for example `name := value`, or fix the typo in its name.'
	},
	AgentCodeInfo{
		code:        'E_CHECK_UNDEFINED_IDENT'
		explanation: 'The identifier does not resolve to any declaration in the current scope.'
		fix:         'Check the spelling, or add the missing import or declaration.'
	},
	AgentCodeInfo{
		code:        'E_CHECK_UNKNOWN_TYPE'
		explanation: 'The named type is not declared or imported in the current scope.'
		fix:         'Declare or import the type, or correct its name.'
	},
	AgentCodeInfo{
		code:        'E_CHECK_TYPE_MISMATCH'
		explanation: 'The value does not match the expected type.'
		fix:         'Convert the value to the expected type, or change the declaration.'
	},
	AgentCodeInfo{
		code:        'E_PARSER_EXPECTED_TYPE'
		explanation: 'The parser expected a type name in this position.'
		fix:         'Replace the token with a valid type name.'
	},
	AgentCodeInfo{
		code:        'E_PARSER_EXPECTED'
		explanation: 'The parser expected a different token here.'
		fix:         'Insert the missing token or remove the unexpected one.'
	},
	AgentCodeInfo{
		code:        'E_CHECK_UNUSED'
		explanation: 'The declaration is never used, which usually indicates dead code or a typo.'
		fix:         'Remove the declaration, use its value, or discard the value with `_` (for example `_ := value`).'
	},
	AgentCodeInfo{
		code:        'E_WARNING'
		explanation: 'A warning that does not stop compilation.'
		fix:         'Address the warning, or confirm it is intentional.'
	},
	AgentCodeInfo{
		code:        'E_NOTICE'
		explanation: 'A notice that does not stop compilation.'
		fix:         'Read the notice; no change may be required.'
	},
	AgentCodeInfo{
		code:        'E_ERROR'
		explanation: 'An error without a more specific code.'
		fix:         'Apply the change indicated by the diagnostic message.'
	},
]

// agent_code_info returns the catalogue entry for a code, or a generic entry
// for a code the catalogue does not know yet.
pub fn agent_code_info(code string) AgentCodeInfo {
	for info in agent_code_infos {
		if info.code == code {
			return info
		}
	}
	return AgentCodeInfo{
		code:        code
		explanation: 'See the referenced documentation for details.'
		fix:         'Apply the change indicated by the diagnostic message.'
	}
}

// agent_explanation returns the rationale for a stable diagnostic code.
pub fn agent_explanation(code string) string {
	return agent_code_info(code).explanation
}

// agent_context_snippet_for_path returns the offending source line for a path-based
// diagnostic that has no token.File.
pub fn agent_context_snippet_for_path(path string, line int) string {
	if line < 1 {
		return ''
	}
	source := os.read_file(path) or { return '' }
	lines := source.split_into_lines()
	if line - 1 >= lines.len {
		return ''
	}
	return lines[line - 1].trim_right('\r')
}

// agent_suggested_fix returns concrete guidance for a stable diagnostic code.
pub fn agent_suggested_fix(code string, message string) string {
	return agent_code_info(code).fix
}
