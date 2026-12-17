module driver

import os

fn test_c_std_downgrade_doc_points_at_existing_section() {
	prefix := 'https://github.com/vlang/v/blob/master/'
	assert c_std_downgrade_doc.starts_with(prefix)
	target := c_std_downgrade_doc.all_after(prefix)
	rel_path := target.all_before('#')
	anchor := target.all_after('#')
	repo_root := os.real_path(os.join_path(os.dir(@FILE), '..', '..', '..'))
	doc_path := os.join_path(repo_root, rel_path)
	assert os.is_file(doc_path), 'missing ${doc_path}'
	content := os.read_file(doc_path)!
	mut anchors := []string{}
	for line in content.split_into_lines() {
		if line.starts_with('#') {
			anchors << line.trim_left('#').trim_space().to_lower().replace(' ', '-')
		}
	}
	assert anchor in anchors, 'no `${anchor}` heading in ${doc_path}'
}
