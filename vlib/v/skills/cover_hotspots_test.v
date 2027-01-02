import os

fn test_cover_hotspots_rank_covered_lines_and_apply_file_filters() {
	root := os.join_path(os.vtmp_dir(), 'hotspots_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'a.json'), '{"file":"a.v","points":[2,10,14]}')!
	os.write_file(os.join_path(root, 'z.json'), '{"file":"z.v","points":[3,7]}')!
	os.write_file(os.join_path(root, 'test.json'), '{"file":"z_test.v","points":[8]}')!
	os.write_file(os.join_path(root, 'ctest.json'), '{"file":"z_test.c.v","points":[6]}')!
	os.write_file(os.join_path(root, 'counts.csv'), 'meta,point,hits\na,0,2\na,1,2\nz,0,2\nz,1,8\ntest,0,10\nctest,0,11\n')!
	args := [@VEXE, '-no-prod-options', 'cover', '--hotspots', '-P', 'false']
	hits := os.exec([...args, root])
	assert hits.exit_code == 0, hits.output
	assert hits.output.split_into_lines().map(it.fields().join(' ')) == ['8 z.v:7:', '2 a.v:2:',
		'2 a.v:10:', '2 z.v:3:'], hits.output
	tests := os.exec([...args, '-S', '-f', 'z_test', root])
	assert tests.exit_code == 0, tests.output
	assert tests.output.split_into_lines().map(it.fields().join(' ')) == [
		'11 z_test.c.v:6:',
		'10 z_test.v:8:',
	], tests.output
}
