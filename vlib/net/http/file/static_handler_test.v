module file

import os
import net.http
import time

const probe_root = os.join_path(os.vtmp_dir(), 'v_testcov_file_handler_${os.getpid()}')

const shared_root = os.join_path(os.vtmp_dir(), 'v_file_handler_shared_${os.getpid()}')

fn testsuite_begin() {
	if os.exists(shared_root) {
		os.rmdir_all(shared_root) or { panic(err) }
	}
}

fn testsuite_end() {
	os.rmdir_all(shared_root) or {}
}

// Tests that change the directory contents use their own tree at probe_root.
fn shared_fixture_folder() string {
	if !os.exists(shared_root) {
		return create_fixture_folder(shared_root)
	}
	return os.norm_path(os.real_path(shared_root))
}

// A fixed tree: a text file, a css file, an index.html and a subfolder holding
// one file. Nothing here listens on a socket - the handler is called directly.
fn create_fixture_folder(root string) string {
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
	os.write_file(os.join_path(root, 'hello.txt'), 'hello world') or { panic(err) }
	os.write_file(os.join_path(root, 'page.css'), 'body{}') or { panic(err) }
	os.write_file(os.join_path(root, 'index.html'), '<h1>index</h1>') or { panic(err) }
	os.write_file(os.join_path(root, 'sub', 'deep.txt'), 'deep') or { panic(err) }
	return os.norm_path(os.real_path(root))
}

fn handler(folder string, index_file string, auto_index bool) StaticHttpHandler {
	return StaticHttpHandler{
		params: StaticServeParams{
			folder:       folder
			index_file:   index_file
			auto_index:   auto_index
			filter_myexe: false
		}
	}
}

fn fetch(mut h StaticHttpHandler, url string) http.Response {
	return h.handle(http.Request{
		url: url
	})
}

fn test_a_regular_file_is_served_with_its_mime_type() {
	folder := shared_fixture_folder()
	mut h := handler(folder, 'index.html', true)
	txt := fetch(mut h, '/hello.txt')
	assert txt.status_code == 200
	assert txt.header.get(.content_type)? == 'text/plain; charset=utf-8'
	assert txt.body == 'hello world'
	css := fetch(mut h, '/page.css')
	assert css.status_code == 200
	assert css.header.get(.content_type)? == 'text/css; charset=utf-8'
	assert css.body == 'body{}'
	deep := fetch(mut h, '/sub/deep.txt')
	assert deep.status_code == 200
	assert deep.body == 'deep'
}

fn test_a_missing_file_yields_the_no_such_file_document() {
	folder := shared_fixture_folder()
	mut h := handler(folder, 'index.html', true)
	for path in ['/missing.txt', '/nope/', '/sub/missing.txt'] {
		r := fetch(mut h, path)
		assert r.status_code == 404
		assert r.header.get(.content_type)? == 'text/html; charset=utf-8'
		assert r.body == '<!DOCTYPE html><h1>no such file</h1>'
	}
}

fn test_the_index_file_answers_the_folder_root() {
	folder := shared_fixture_folder()
	mut h := handler(folder, 'index.html', true)
	for path in ['/', '/index.html'] {
		r := fetch(mut h, path)
		assert r.status_code == 200
		assert r.body == '<h1>index</h1>'
	}
	// with auto_index off the root is still answerable, because index.html is
	// there to be read directly
	mut plain := handler(folder, 'index.html', false)
	plain_root := fetch(mut plain, '/')
	assert plain_root.status_code == 200
	assert plain_root.body == '<h1>index</h1>'
}

fn test_auto_index_lists_the_folder_when_no_index_file_is_configured() {
	folder := shared_fixture_folder()
	mut h := handler(folder, '', true)
	r := fetch(mut h, '/')
	assert r.status_code == 200
	assert r.body.contains('<title>Index of local folder </title>')
	// uri_path is empty here, so the table starts with the "no entries" row
	assert r.body.contains('<td>---</td>')
	// directories are listed before files, and directories get no size cell
	sub_row := r.body.index('<a href="/sub">sub/</a>') or { -1 }
	file_row := r.body.index('<a href="/hello.txt">hello.txt</a>') or { -1 }
	assert sub_row > 0 && file_row > sub_row
}

fn test_directory_listing_escapes_untrusted_names() {
	$if windows {
		// Windows forbids angle brackets and double quotes in file names.
		return
	}
	folder := create_fixture_folder(probe_root)
	defer {
		os.rmdir_all(folder) or {}
	}
	img_name := '<img src=x onerror=alert(1)>.txt'
	quote_name := '" onmouseover=alert(1) x=".txt'
	plus_name := 'a+b.txt'
	unsafe_dir := '<svg onload=alert(1)>'
	os.write_file(os.join_path(folder, img_name), 'image payload')!
	os.write_file(os.join_path(folder, quote_name), 'quote payload')!
	os.write_file(os.join_path(folder, plus_name), 'plus payload')!
	os.mkdir_all(os.join_path(folder, unsafe_dir))!
	os.rm(os.join_path(folder, 'index.html'))!
	mut h := handler(folder, 'index.html', true)

	root := fetch(mut h, '/')
	assert root.status_code == 200
	assert root.body.contains('&lt;img src=x onerror=alert(1)&gt;.txt')
	assert !root.body.contains('<img src=x onerror=alert(1)>')
	assert root.body.contains('&#34; onmouseover=alert(1) x=&#34;.txt')
	assert root.body.contains('href="/%3Cimg%20src=x%20onerror=alert%281%29%3E.txt"')
	assert root.body.contains('href="/%22%20onmouseover=alert%281%29%20x=%22.txt"')
	assert root.body.contains('href="/a%2Bb.txt"')
	assert !root.body.contains('href="/" onmouseover=')
	assert fetch(mut h, url_path_escape('/${img_name}')).body == 'image payload'
	assert fetch(mut h, url_path_escape('/${quote_name}')).body == 'quote payload'
	assert fetch(mut h, url_path_escape('/${plus_name}')).body == 'plus payload'

	unsafe_dir_url := url_path_escape('/${unsafe_dir}')
	dir_listing := fetch(mut h, unsafe_dir_url + '/')
	assert dir_listing.status_code == 200
	assert dir_listing.body.contains('<title>Index of local folder &lt;svg onload=alert(1)&gt;</title>')
	assert dir_listing.body.contains('href="${unsafe_dir_url}"')
	assert dir_listing.body.contains('&lt;svg onload=alert(1)&gt;</a>')
}

fn test_directory_listing_escapes_portable_untrusted_names() {
	folder := create_fixture_folder(probe_root)
	defer { os.rmdir_all(folder) or {} }
	name := "a&b' +.txt"
	dir_name := "folder&'"
	os.write_file(os.join_path(folder, name), 'portable payload')!
	os.mkdir_all(os.join_path(folder, dir_name))!
	os.rm(os.join_path(folder, 'index.html'))!
	mut h := handler(folder, 'index.html', true)
	root := fetch(mut h, '/')
	assert root.status_code == 200
	assert root.body.contains('a&amp;b&#39; +.txt')
	assert !root.body.contains(name)
	assert root.body.contains('href="/a&amp;b%27%20%2B.txt"')
	assert fetch(mut h, url_path_escape('/${name}')).body == 'portable payload'
	listing := fetch(mut h, url_path_escape('/${dir_name}/'))
	assert listing.status_code == 200
	assert listing.body.contains('folder&amp;&#39;')
	assert !listing.body.contains(dir_name)
}

fn test_a_directory_without_an_index_file_is_listed() {
	folder := shared_fixture_folder()
	mut h := handler(folder, 'index.html', true)
	redirect := fetch(mut h, '/sub?x=a+b')
	assert redirect.status_code == 301
	assert redirect.header.get(.location)? == '/sub/?x=a+b'
	a := fetch(mut h, '/sub/')
	assert a.status_code == 200
	assert a.body.contains('<title>Index of local folder sub</title>')
	assert a.body.contains('<a href="/sub/deep.txt">deep.txt</a>')
	assert a.body.contains('<td>4</td>')
	// with auto_index off, a directory that has no index file is a 404
	mut plain := handler(folder, 'index.html', false)
	missing := fetch(mut plain, '/sub')
	assert missing.status_code == 404
	assert missing.body == '<!DOCTYPE html><h1>no such file</h1>'
}

fn test_the_query_string_and_percent_escapes_are_stripped() {
	folder := shared_fixture_folder()
	mut h := handler(folder, 'index.html', true)
	assert fetch(mut h, '/hello.txt?x=1').body == 'hello world'
	// %68 is 'h'; the URL is decoded before the path is built
	assert fetch(mut h, '/%68ello.txt').body == 'hello world'
	// A malformed escape is rejected before the file path is resolved.
	assert fetch(mut h, '/%zz').status_code == 400
}

fn test_a_path_escaping_the_base_folder_is_forbidden() {
	folder := shared_fixture_folder()
	mut h := handler(folder, 'index.html', true)
	r := fetch(mut h, '/../hello.txt')
	assert r.status_code == 403
	assert r.body == '<h1>forbidden</h1>'
	// a `..` that stays inside the folder is still allowed
	inside := fetch(mut h, '/sub/../hello.txt')
	assert inside.status_code == 200
	assert inside.body == 'hello world'
}

fn test_a_sibling_with_a_shared_name_prefix_is_forbidden() {
	os.rmdir_all(probe_root) or {}
	os.mkdir_all(probe_root) or { panic(err) }
	sibling := '${probe_root}_secret'
	os.mkdir_all(sibling) or { panic(err) }
	os.write_file(os.join_path(sibling, 'leak.txt'), 'leaked') or { panic(err) }
	defer {
		os.rmdir_all(probe_root) or {}
		os.rmdir_all(sibling) or {}
	}
	folder := os.norm_path(os.real_path(probe_root))
	mut h := handler(folder, 'index.html', true)
	for parent in ['..', '%2e%2e'] {
		r := fetch(mut h, '/${parent}/${os.file_name(sibling)}/leak.txt')
		assert r.status_code == 403
		assert r.body == '<h1>forbidden</h1>'
	}
}

fn test_symlinks_cannot_escape_the_served_folder() {
	$if windows {
		return
	}
	folder := create_fixture_folder(probe_root)
	sibling := '${folder}_secret'
	os.mkdir_all(sibling)!
	os.write_file(os.join_path(sibling, 'leak.txt'), 'leaked')!
	defer {
		os.rmdir_all(folder) or {}
		os.rmdir_all(sibling) or {}
	}
	os.symlink(sibling, os.join_path(folder, 'outside'))!
	os.symlink(os.join_path(folder, 'sub'), os.join_path(folder, 'inside'))!
	mut h := handler(folder, 'index.html', true)
	outside := fetch(mut h, '/outside/leak.txt')
	assert outside.status_code == 403
	assert outside.body == '<h1>forbidden</h1>'
	inside := fetch(mut h, '/inside/deep.txt')
	assert inside.status_code == 200
	assert inside.body == 'deep'
	os.rm(os.join_path(folder, 'index.html'))!
	os.symlink(os.join_path(sibling, 'leak.txt'), os.join_path(folder, 'index.html'))!
	assert fetch(mut h, '/index.html').status_code == 403
	for auto_index in [true, false] {
		mut indexed := handler(folder, 'index.html', auto_index)
		response := fetch(mut indexed, '/')
		assert response.status_code == 403
		assert response.body == '<h1>forbidden</h1>'
	}
	os.rm(os.join_path(folder, 'index.html'))!
	os.symlink(os.join_path(folder, 'sub', 'deep.txt'), os.join_path(folder, 'index.html'))!
	for auto_index in [true, false] {
		mut indexed := handler(folder, 'index.html', auto_index)
		response := fetch(mut indexed, '/')
		assert response.status_code == 200
		assert response.body == 'deep'
	}
}

fn test_serving_the_filesystem_root_preserves_descendant_access() {
	$if windows {
		return
	}
	folder := shared_fixture_folder()
	mut h := handler(os.path_separator, 'index.html', false)
	r := fetch(mut h, '${folder}/hello.txt')
	assert r.status_code == 200
	assert r.body == 'hello world'
}

fn test_parent_row_closes_its_anchor() {
	folder := shared_fixture_folder()
	mut h := handler(folder, 'index.html', true)
	r := fetch(mut h, '/sub/')
	assert r.body.contains('<td><a href="/sub/..">..</a></td>')
}

fn test_directory_urls_and_literal_path_characters() ! {
	folder := create_fixture_folder(probe_root)
	defer { os.rmdir_all(folder) or {} }
	mut h := handler(folder, 'index.html', true)
	os.write_file(os.join_path(folder, 'sub', 'index.html'), 'index')!
	assert fetch(mut h, '/sub').header.get(.location)? == '/sub/'
	assert fetch(mut h, '/sub/').body == 'index'
	os.write_file(os.join_path(folder, 'a+b.txt'), 'plus')!
	assert fetch(mut h, '/a+b.txt').body == 'plus'
	$if !windows {
		os.write_file(os.join_path(folder, 'a?b.txt'), 'question')!
		assert fetch(mut h, '/a%3Fb.txt?q=1').body == 'question'
	}
	os.write_file(os.join_path(folder, myexe_name + '.txt'), 'similar')!
	assert get_folder_index_html(folder, '', true).contains(myexe_name + '.txt')
	assert myexe_name == os.file_name(os.executable())
}

fn test_path_to_entity_builds_uri_relative_urls() {
	folder := shared_fixture_folder()
	inner := path_to_entity(os.join_path(folder, 'sub', 'deep.txt'), 'sub')
	assert inner.fname == 'deep.txt'
	assert inner.url == '/sub/deep.txt'
	assert inner.typ == .regular
	root := path_to_entity(os.join_path(folder, 'hello.txt'), '')
	assert root.url == '/hello.txt'
	// the modification time is taken from the inode, so it is not the zero time
	assert root.mod_time.unix() > 0
	dir := path_to_entity(os.join_path(folder, 'sub'), '')
	assert dir.typ == .directory
	assert dir.url == '/sub'
	// an unreadable path still produces an entity, with a zero mtime
	ghost := path_to_entity(os.join_path(folder, 'nope.txt'), 'x')
	assert ghost.fname == 'nope.txt'
	assert ghost.url == '/x/nope.txt'
	assert ghost.mod_time == time.unix(0)
}
