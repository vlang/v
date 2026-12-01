module types

import os
import v.cmdexec

fn test_import_used_only_in_veb_template_is_not_unused() {
	root := os.join_path(os.vtmp_dir(), 'v3_template_import_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'views'))!
	os.mkdir_all(os.join_path(root, 'web', 'templates'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main

import veb
import web

fn main() {
	mut app := &web.App{}
	veb.run[web.App, web.Context](mut app, 0)
}
')!
	os.write_file(os.join_path(root, 'views', 'views.v'), "module views

pub fn icon(name string) string {
	return '<svg>\${name}</svg>'
}
")!
	os.write_file(os.join_path(root, 'web', 'home.v'), "module web

import veb
import views

pub struct Context {
	veb.Context
}

pub struct App {
	veb.StaticHandler
}

@['/']
pub fn (mut app App) home(mut ctx Context) veb.Result {
	return $veb.html('templates/home.html')
}
")!
	os.write_file(os.join_path(root, 'web', 'templates', 'home.html'), "<div>@{views.icon('home')}</div>\n")!

	res := cmdexec.run(@VEXE, ['-check', root])
	assert res.exit_code == 0, res.output
	assert !res.output.contains('is imported but never used'), res.output
}
