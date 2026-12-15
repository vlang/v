module json2

import os

fn test_doc_accessors_preserve_document_under_ownership() {
	root := os.join_path(os.vtmp_dir(), 'json2_doc_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import json2

fn main() {
	doc := json2.new_doc(json2.Any(map[string]json2.Any{"a": json2.Any("one")}), json2.DecoderOptions{})
	first := doc.value("a")
	second := doc.value("a")
	assert first.str() == "one"
	assert second.str() == "one"
	assert doc.value_opt("a")!.str() == "one"
	assert (doc.get("a") or { panic("missing a") }).str() == "one"
	assert doc.get("missing") == none
	root := doc.to_any()
	assert root.str() == \'{"a":"one"}\'
	assert doc.str() == \'{"a":"one"}\'
}
')!
	out := os.exec([@VEXE, '-gc', 'none', '-ownership', 'run', source])
	assert out.exit_code == 0, out.output
}
