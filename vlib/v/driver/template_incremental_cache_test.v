module main

import os

fn template_cache_build(root string, cache string, name string) string {
	binary := os.join_path(root, name)
	compiled := os.exec(['env', 'V3_INTERNAL_CACHE_FORCE_SOURCE=', 'V3_CACHE_FORCE_SOURCE=',
		'V3_CACHE_DISABLE_INCREMENTAL=', 'V3CACHE=${cache}', 'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1',
		@VEXE, '-gc', 'none', '-cc', 'clang', '-show-timings', '-o', binary, root])
	assert compiled.exit_code == 0, compiled.output
	return compiled.output
}

fn template_cache_output(root string, name string) string {
	result := os.exec([os.join_path(root, name)])
	assert result.exit_code == 0, result.output
	return result.output.trim_space()
}

fn template_manifest_signatures(cache string) map[string]string {
	manifests := os.walk_ext(cache, '.incremental.manifest')
	assert manifests.len == 1, manifests.str()
	mut signatures := map[string]string{}
	for line in os.read_lines(manifests[0]) or { panic(err) } {
		if line.starts_with('v3-incremental-functions-') || line.trim_space().len == 0 {
			continue
		}
		parts := line.split('\t')
		assert parts.len == 3, line
		signatures[parts[2]] = parts[1]
	}
	return signatures
}

fn template_cache_names(signatures map[string]string) []string {
	mut names := signatures.keys().filter(it.starts_with('__v_html_templates.__v_html_'))
	names.sort()
	return names
}

fn test_template_edit_rebuilds_only_that_template_function() ! {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_template_incremental_${os.getpid()}')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(os.join_path(root, 'templates'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'template_incremental' }\n")!
	template_a := os.join_path(root, 'templates', 'a.html')
	template_b := os.join_path(root, 'templates', 'b.html')
	os.write_file(template_a, '@params name string\n<p>A:\${name}</p>\n')!
	os.write_file(template_b, '@params name string\n<p>B:\${name}</p>\n')!
	os.write_file(os.join_path(root, 'main.v'), "module main\nimport x.templating.html\nfn main() {\n\tprintln(\$html('templates/a.html', 'x'))\n\tprintln(\$html('templates/b.html', 'y'))\n}\n")!
	template_cache_build(root, cache, 'cold')
	assert template_cache_output(root, 'cold') == '<p>A:x</p>\n\n<p>B:y</p>'
	cold := template_manifest_signatures(cache)
	names := template_cache_names(cold)
	assert names.len == 2, cold.str()
	main_signature := cold['main']

	os.write_file(template_a, '@params name string\n<p>A-edited:\${name}</p>\n')!
	warm_a := template_cache_build(root, cache, 'warm_a')
	assert warm_a.contains('cgen (incremental)'), warm_a
	assert template_cache_output(root, 'warm_a') == '<p>A-edited:x</p>\n\n<p>B:y</p>'
	after_a := template_manifest_signatures(cache)
	assert template_cache_names(after_a) == names
	assert after_a['main'] == main_signature
	assert after_a[names[0]] != cold[names[0]]
	assert after_a[names[1]] == cold[names[1]]

	os.write_file(template_b, '@params name string\n<p>B-edited:\${name}</p>\n')!
	warm_b := template_cache_build(root, cache, 'warm_b')
	assert warm_b.contains('cgen (incremental)'), warm_b
	assert template_cache_output(root, 'warm_b') == '<p>A-edited:x</p>\n\n<p>B-edited:y</p>'
	after_b := template_manifest_signatures(cache)
	assert template_cache_names(after_b) == names
	assert after_b['main'] == main_signature
	assert after_b[names[0]] == after_a[names[0]]
	assert after_b[names[1]] != after_a[names[1]]
}

fn test_template_edit_reaching_previously_unused_partial_stays_correct() ! {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_template_incremental_reach_${os.getpid()}')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(os.join_path(root, 'templates'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'template_reach' }\n")!
	template_a := os.join_path(root, 'templates', 'a.html')
	os.write_file(template_a, '<p>A</p>\n')!
	os.write_file(os.join_path(root, 'templates', 'b.html'), '<p>B</p>\n')!
	os.write_file(os.join_path(root, 'main.v'), "module main\nimport x.templating.html\nfn unused() {\n\tprintln(\$html('templates/b.html'))\n}\nfn main() {\n\tprintln(\$html('templates/a.html'))\n}\n")!
	template_cache_build(root, cache, 'cold')
	assert template_cache_output(root, 'cold') == '<p>A</p>'
	os.write_file(template_a, "<p>A @html('b.html')</p>\n")!
	template_cache_build(root, cache, 'warm')
	warm := template_cache_output(root, 'warm')
	assert warm.contains('<p>A ') && warm.contains('<p>B</p>'), warm
}

fn test_legacy_tmpl_edit_invalidates_incremental_cache() ! {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_legacy_tmpl_incremental_${os.getpid()}')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(cache)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'legacy_tmpl_incremental' }\n")!
	template_path := os.join_path(root, 't.html')
	os.write_file(template_path, '<p>A</p>\n')!
	os.write_file(os.join_path(root, 'main.v'), "module main\nfn main() {\n\tprintln(\$tmpl('t.html'))\n}\n")!
	template_cache_build(root, cache, 'cold')
	assert template_cache_output(root, 'cold') == '<p>A</p>'
	os.write_file(template_path, '<p>B</p>\n')!
	template_cache_build(root, cache, 'warm')
	assert template_cache_output(root, 'warm') == '<p>B</p>'
}
