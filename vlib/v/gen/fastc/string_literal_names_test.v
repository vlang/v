module fastc

import v.flat

// A struct field default depends on the constants its code names; one with an interpolation
// or a comment is taken to, since their contents are not parsed, but a constant's name in
// plain string text is not a reference.
fn test_fastc_field_defaults_reference_constants_inside_interpolations() {
	constants := {
		'main.prefix': 'string'
	}
	for default_source, references in {
		'prefix':                   true
		"'\${prefix}'":             true
		"'\${'-' + prefix}'":       true
		"'\${/* note /*/ prefix}'": true
		"r'\${prefix}'":            true
		"'prefix' /* note */":      true
		"'prefix'":                 false
		"r'C:\\' + 'prefix'":       false
	} {
		fields := {
			'main.Item': [FastcStructField{
				name:           'label'
				typ:            flat.source_type_string
				default_source: default_source
			}]
		}
		assert fastc_field_defaults_reference_constants(fields, constants) == references, default_source
	}
}
