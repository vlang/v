import os

fn test_fixed_array_element_keeps_its_module_in_generic_callback() {
	project := os.join_path(os.dir(@FILE), 'project')
	for jobs in ['1', '2', '4'] {
		os.setenv('VJOBS', jobs, true)
		res := os.exec([@VEXE, '-nocache', 'run', project])
		assert res.exit_code == 0, 'VJOBS=${jobs}: ${res.output}'
		assert res.output.trim_space() == 'one'
	}
}
