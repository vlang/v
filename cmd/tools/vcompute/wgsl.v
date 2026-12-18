module main

import os

// validate_wgsl runs naga on `source_path`; without an output file naga only
// validates.
fn validate_wgsl(naga string, source_path string) ! {
	result := os.exec([naga, source_path])
	if result.exit_code != 0 {
		return error('naga failed to validate ${source_path} (exit ${result.exit_code}): ' +
			tool_output(result.output))
	}
}

// wgsl_validator_version reports the naga version, or an empty string when the
// tool does not report one.
fn wgsl_validator_version(naga string) string {
	return tool_version(naga, ['--version']) or { '' }
}
