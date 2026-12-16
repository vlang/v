module main

import os

fn write_tmpl_parallel_file(root string, relative_path string, content string) ! {
	path := os.join_path(root, relative_path)
	os.mkdir_all(os.dir(path))!
	os.write_file(path, content)!
}

// A typed template that includes another typed template is emitted as two
// generated functions. A parallel parse of the module must not report the
// generated names as invalid user identifiers.
fn test_typed_template_partials_compile_in_parallel_parse() {
	root := os.join_path(os.vtmp_dir(), 'v3_tmpl_html_parallel_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}

	write_tmpl_parallel_file(root, 'v.mod', "Module { name: 'tmpl_parallel' }\n")!
	write_tmpl_parallel_file(root, 'templates/layouts/base.html', r"@params page &Page, content string
@html('../partials/head.html', page)
${content}
")!
	write_tmpl_parallel_file(root, 'templates/partials/head.html', r"@params page &Page
<head>${page.title}</head>
")!
	write_tmpl_parallel_file(root, 'web/a.v', r"module web

import x.templating.html

pub struct Page {
pub:
	title string
}

pub fn render(page &Page, content string) html.Html {
	return $html('templates/layouts/base.html', page, content)
}
")!

	// Keep the web module above the parallel parse thresholds (4 files, 128 KiB).
	padding := '/*' + ' '.repeat(45 * 1024) + '*/\n'
	for index in 1 .. 4 {
		write_tmpl_parallel_file(root, 'web/${index}.v', 'module web\n\n${padding}pub fn helper_${index}() int { return ${index} }\n')!
	}
	write_tmpl_parallel_file(root, 'main.v', r"module main

import web

fn main() {
	println(web.render(&web.Page{ title: 'ok' }, 'body'))
}
")!

	result := os.exec([@VEXE, '-nocache', '-nocolor', '-check', root])
	assert result.exit_code == 0, result.output
}
