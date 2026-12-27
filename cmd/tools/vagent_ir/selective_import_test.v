module main

fn test_chop_keeps_selective_imports_without_qualified_calls() {
	ir := AgentIr{
		imports: [ImportIr{ path: 'os' }, ImportIr{ path: 'strings' }]
	}
	for declaration in ['import os { ls }', 'import os {\n\tls\n}'] {
		content := '${declaration}\nimport strings // unused\n\nfn main() {\n\tprintln(ls(".")!)\n}\n'
		lines := content.split_into_lines()
		drops := import_drop_ranges(ir, content, lines, content)
		assert drops.len == 1
		assert drops[0].import_path == 'strings'
		assert chop_source(lines, drops) == '${declaration}\n\nfn main() {\n\tprintln(ls(".")!)\n}\n'
	}
}

fn test_chop_keeps_alias_with_extra_spacing() {
	ir := AgentIr{ imports: [ImportIr{ path: 'os' }] }
	content := 'import os  as sys\nfn main() { println(sys.getpid()) }\n'
	assert import_drop_ranges(ir, content, content.split_into_lines(), content).len == 0
}
