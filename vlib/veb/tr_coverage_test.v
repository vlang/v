module veb

import os

fn test_raw_returns_html_unchanged() {
	assert '${raw('<b>hi</b>')}' == '<b>hi</b>'
}

fn test_load_tr_map_reads_the_veb_translations_directory() {
	old_dir := os.getwd()
	os.chdir(os.dir(@FILE)) or { panic(err) }
	defer {
		os.chdir(old_dir) or {}
	}
	translations := load_tr_map()
	assert translations['en']['msg_hello'] == 'Hello'
	assert translations['pt-br']['msg_hello'] == 'Olá'
}

fn test_tr_and_tr_plural_return_the_key_when_it_is_missing() {
	assert tr('zz', 'missing_key') == 'missing_key'
	assert tr_plural('zz', 'missing_key', 2) == 'missing_key'
}
