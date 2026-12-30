module main

import os
import v.vmod

fn test_write_vmod_preserves_quotes_in_answers() {
	root := os.join_path(os.vtmp_dir(), 'vcreate_manifest_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	wd := os.getwd()
	os.chdir(root)!
	defer {
		os.chdir(wd) or {}
	}
	project := Create{
		name:        'demo'
		description: "It's a tool"
		version:     '1.2.3'
		license:     'Author\'s "custom" license'
	}
	project.write_vmod()
	manifest := vmod.from_file('v.mod')!
	assert manifest.description == project.description
	assert manifest.version == project.version
	assert manifest.license == project.license
}
