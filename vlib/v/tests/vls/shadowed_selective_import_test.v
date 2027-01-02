import os
import v.cmdexec

const fixture_dir = os.join_path(@VMODROOT, 'vlib', 'v', 'tests', 'vls', 'shadowed_selective_import')

// other/b.v selects the type `Item` of colors, while other/a.v declares an `Item` of its own.
fn test_definition_of_a_selected_type_that_hides_one_of_the_module() {
	imported := 'colors/colors.v:3:11'
	local := 'other/a.v:3:7'
	for query, expected in {
		'b.v:3:gd^17': imported
		'b.v:5:gd^19': imported
		'b.v:6:gd^11': imported
		'b.v:7:gd^27': imported
		'b.v:7:gd^32': 'colors/colors.v:8:12'
		'a.v:8:gd^9':  local
	} {
		answer := cmdexec.run_in_merged(@VEXE, ['-w', '-check', '-json-errors', '-nocolor', '-vls-mode',
			'-line-info', 'other/${query}', 'other'], fixture_dir)
		assert answer.exit_code == 0, answer.output
		assert answer.output.trim_space().replace('\\', '/').ends_with(expected), '${query}: ${answer.output}'
	}
}
