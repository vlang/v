module i18n

import os
import math
import time

fn test_load_tr_map_from_dir() {
	translations := load_tr_map_from_dir(os.join_path(os.dir(@FILE), 'testdata', 'translations'))

	assert 'en' in translations
	assert 'pt-br' in translations
	assert translations['en']['msg_hello'] == 'Hello'
	assert translations['pt-br']['msg_hello'] == 'Ola'
}

fn test_tr_from_map_returns_key_for_missing_translation() {
	translations := load_tr_map_from_dir(os.join_path(os.dir(@FILE), 'testdata', 'translations'))

	assert tr_from_map(translations, 'en', 'missing_key') == 'missing_key'
}

fn test_tr_plural_from_map() {
	translations := {
		'ru': {
			'goods': 'товар|а|ов'
		}
	}

	assert tr_plural_from_map(translations, 'ru', 'goods', 1) == 'товар'
	assert tr_plural_from_map(translations, 'ru', 'goods', 2) == 'товара'
	assert tr_plural_from_map(translations, 'ru', 'goods', 5) == 'товаров'
}

fn test_load_tr_map_from_dir_reads_json_files() {
	translations := load_tr_map_from_dir(os.join_path(os.dir(@FILE), 'testdata', 'translations'))

	// keys from a `<lang>.json` file next to the `.tr` files
	assert translations['en']['msg_bye'] == 'Bye'
	// nested objects are flattened with `.`
	assert translations['en']['menu.file'] == 'File'
	assert translations['en']['menu.edit.undo'] == 'Undo'
	// non string scalars are usable as well
	assert translations['en']['answer'] == '42'
	assert translations['en']['missing'] == 'null'
}

fn test_tr_files_win_over_json_for_the_same_key() {
	translations := load_tr_map_from_dir(os.join_path(os.dir(@FILE), 'testdata', 'translations'))

	// en.json defines msg_hello as 'Hello from JSON', en.tr as 'Hello'
	assert translations['en']['msg_hello'] == 'Hello'
}

fn test_json_in_a_language_subdirectory_is_namespaced_by_file_name() {
	translations := load_tr_map_from_dir(os.join_path(os.dir(@FILE), 'testdata', 'translations'))

	assert 'zh' in translations
	assert translations['zh']['dashboard.title'] == '仪表板'
	assert translations['zh']['dashboard.widgets.clock'] == '时钟'
}

fn test_load_tr_map_from_files_reads_texts_like_a_directory() {
	translations := load_tr_map_from_files({
		'en.tr':             'msg_hello\nHello\n-----\ngoods\ngoods|item|items\n'
		'en.json':           '{"msg_hello": "Hello from JSON", "menu": {"file": "File"}}'
		'zh/dashboard.json': '{"title": "仪表板"}'
		'notes.txt':         'not a translation'
	})

	assert translations['en']['msg_hello'] == 'Hello'
	assert translations['en']['goods'] == 'goods|item|items'
	assert translations['en']['menu.file'] == 'File'
	assert translations['zh']['dashboard.title'] == '仪表板'
	assert translations.len == 2
}

fn test_load_tr_map_from_embedded_matches_the_directory() {
	embedded := load_tr_map_from_embedded('testdata/translations', [
		$embed_file('testdata/translations/en.tr'),
		$embed_file('testdata/translations/en.json'),
		$embed_file('testdata/translations/pt-br.tr'),
		$embed_file('./testdata/translations/zh/dashboard.json'),
	])

	assert embedded == load_tr_map_from_dir(os.join_path(os.dir(@FILE), 'testdata', 'translations'))
	assert tr_from_map(embedded, 'pt-br', 'msg_hello') == 'Ola'
}

fn test_embedded_relative_path_is_taken_inside_the_translations_directory() {
	assert embedded_relative_path('translations', 'translations/en.tr') == 'en.tr'
	assert embedded_relative_path('../../translations', '../../translations/zh/dashboard.json') == 'zh/dashboard.json'
	assert embedded_relative_path('./translations/', 'translations/zh/dashboard.json') == 'zh/dashboard.json'
	assert embedded_relative_path('', 'en.tr') == 'en.tr'
	// a file outside the directory is read as if it were directly in it
	assert embedded_relative_path('translations', 'other/en.json') == 'en.json'
}

fn test_load_tr_map_from_files_accepts_either_path_separator() {
	translations := load_tr_map_from_files({
		'zh\\dashboard.json':                 '{"title": "仪表板"}'
		os.join_path('ja', 'dashboard.json'): '{"title": "ダッシュボード"}'
		'legacy\\ru.tr':                      'msg_hello\nПривет\n'
		'mixed/pt\\pt-br.tr':                 'msg_hello\nOla\n'
	})

	assert translations['zh']['dashboard.title'] == '仪表板'
	assert translations['ja']['dashboard.title'] == 'ダッシュボード'
	assert translations['ru']['msg_hello'] == 'Привет'
	assert translations['pt-br']['msg_hello'] == 'Ola'
	assert translations.len == 4
}

fn test_load_tr_map_from_files_resolves_dot_segments() {
	translations := load_tr_map_from_files({
		os.join_path('.', 'en.json'):     '{"title": "Dashboard"}'
		'locales/../ru.json':             '{"title": "Панель"}'
		'zh/./widgets/../dashboard.json': '{"title": "仪表板"}'
		'..\\ja.tr':                      'msg_hello\nこんにちは\n'
	})

	// each resolves to where the directory loader would find it
	assert translations['en']['title'] == 'Dashboard'
	assert translations['ru']['title'] == 'Панель'
	assert translations['zh']['dashboard.title'] == '仪表板'
	assert translations['ja']['msg_hello'] == 'こんにちは'
	assert translations.len == 4
}

fn test_load_tr_map_from_dir_skips_unreadable_tr_file() {
	tmp := os.join_path(os.vtmp_dir(), 'i18n_${os.getpid()}_unreadable')
	os.mkdir_all(tmp)!
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.write_file(os.join_path(tmp, 'de.tr'), 'hello\nHallo\n-----\n')!
	$if windows {
		return
	}
	link := os.join_path(tmp, 'en.tr')
	os.symlink(os.join_path(tmp, 'missing'), link)!
	assert link in os.walk_ext(tmp, '.tr')
	translations := load_tr_map_from_dir(tmp)
	assert translations['de']['hello'] == 'Hallo'
}

fn test_parse_tr_text_accepts_final_separator_without_newline() {
	translations := load_tr_map_from_files({
		'en.tr': 'hello\nHello\n-----'
	})
	assert translations['en']['hello'] == 'Hello'
}

fn test_clean_slash_path_folds_dot_segments_on_every_platform() {
	assert clean_slash_path('./zh\\dashboard.json') == 'zh/dashboard.json'
	assert clean_slash_path('locales/../en.json') == 'en.json'
	assert clean_slash_path('../../translations/./en.tr') == '../../translations/en.tr'
	assert clean_slash_path('a/b/../../../en.tr') == '../en.tr'
	assert embedded_relative_path('./translations', 'translations/./zh/../en.tr') == 'en.tr'
}

fn test_option_lookup_uses_inline_fallback_for_missing_or_empty_values() {
	translations := {
		'en': {
			'hello': 'Hello'
			'empty': ''
		}
	}
	assert tr_from_map_opt(translations, 'en', 'hello') or { 'Fallback' } == 'Hello'
	assert tr_from_map_opt(translations, 'en', 'missing') or { 'Fallback' } == 'Fallback'
	assert tr_from_map_opt(translations, 'en', 'empty') or { 'Fallback' } == 'Fallback'
	assert tr_from_map_opt(translations, 'unknown', 'hello') or { 'Fallback' } == 'Fallback'
	assert tr_opt('unknown', 'missing') or { 'Fallback' } == 'Fallback'
	assert tr_plural_opt('unknown', 'missing', 2) or { 'Fallback' } == 'Fallback'
}

fn test_option_lookup_checks_default_language_before_missing_policy() {
	translations := {
		'zh': {
			'hello': '你好'
			'empty': ''
		}
		'en': {
			'hello':   'Hello'
			'empty':   'Present'
			'only_en': 'English'
		}
	}
	config := LookupConfig{ default_language: 'en' }
	assert tr_from_map_opt(translations, 'zh', 'hello', config) or { 'Fallback' } == '你好'
	assert tr_from_map_opt(translations, 'zh', 'empty', config) or { 'Fallback' } == 'Present'
	assert tr_from_map_opt(translations, 'zh', 'only_en', config) or { 'Fallback' } == 'English'
	assert tr_from_map_opt(translations, 'unknown', 'only_en', config) or { 'Fallback' } == 'English'
	assert tr_from_map_opt(translations, 'zh', 'missing', config) or { 'Fallback' } == 'Fallback'
	assert tr_from_map_opt(translations, 'zh', 'hello', missing_key_behavior: .key) or { 'Fallback' } == '你好'
}

fn test_option_lookup_missing_policy_is_local_and_preserves_legacy_behavior() {
	translations := {
		'en': {
			'empty': ''
		}
	}
	for key in ['missing', 'empty', 'a|b|c'] {
		assert tr_from_map_opt(translations, 'en', key, missing_key_behavior: .key) or { 'Fallback' } == key
		assert tr_from_map_opt(translations, 'en', key, missing_key_behavior: .empty) or { 'Fallback' } == ''
		assert tr_plural_from_map_opt(translations, 'en', key, 2, missing_key_behavior: .key) or { 'Fallback' } == key
		assert tr_plural_from_map_opt(translations, 'en', key, 2, missing_key_behavior: .empty) or { 'Fallback' } == ''
		assert tr_from_map_opt(translations, 'en', key) or { 'Fallback' } == 'Fallback'
		assert tr_from_map(translations, 'en', key) == key
		assert tr_plural_from_map(translations, 'en', key, 2) == key
	}
}

fn test_option_plural_lookup_uses_the_existing_plural_rules_and_fallback() {
	translations := {
		'ru': {
			'goods':     'товар|а|ов'
			'plain':     'Plain'
			'malformed': 'a|b'
			'empty':     ''
		}
		'en': {
			'empty':   'item|s|s'
			'only_en': 'item|s|s'
		}
	}
	for amount, expected in {
		1:  'товар'
		2:  'товара'
		5:  'товаров'
		11: 'товаров'
		22: 'товара'
	} {
		assert tr_plural_from_map_opt(translations, 'ru', 'goods', amount) or { 'Fallback' } == expected
	}
	assert tr_plural_from_map_opt(translations, 'ru', 'plain', 2) or { 'Fallback' } == 'Plain'
	assert tr_plural_from_map_opt(translations, 'ru', 'malformed', 2) or { 'Fallback' } == 'a|b'
	assert tr_plural_from_map_opt(translations, 'ru', 'empty', 2) or { 'Fallback' } == 'Fallback'
	assert tr_plural_from_map_opt(translations, 'ru', 'empty', 2, default_language: 'en') or { 'Fallback' } == 'items'
	assert tr_plural_from_map_opt(translations, 'unknown', 'only_en', 1, default_language: 'en') or { 'Fallback' } == 'item'
}

fn test_formatter_numbers() {
	en := new_formatter('en')!
	de := new_formatter('de-DE')!
	fr := new_formatter('fr-FR')!
	assert en.number_int(1234567) == '1,234,567'
	assert de.number_int(1234567) == '1.234.567'
	assert fr.number_int(1234567) == '1 234 567'
	assert en.number_int(-42) == '-42'
	assert en.number(1234567.891, 2) == '1,234,567.89'
	assert de.number(1234567.891, 2) == '1.234.567,89'
	assert fr.number(1234567.891, 2) == '1 234 567,89'
	assert en.number(0.125, 2) == '0.13', 'half must round up'
	assert en.number(-9876.543, 2) == '-9,876.54'
	assert en.number(42.0, 0) == '42'
	assert en.number(-0.001, 2) == '0.00', 'negative zero normalizes'
	new_formatter('xx') or {
		assert err.msg() == 'i18n: unsupported locale `xx`'
		return
	}
	assert false, 'unknown locale must error'
}

fn test_percent_rounds_after_shifting_decimal_point() ! {
	en := new_formatter('en')!
	de := new_formatter('de')!
	assert en.percent(math.nextafter(0.0055, 0)) == '0.5%'
	assert en.percent(0.0055) == '0.6%'
	assert en.percent(math.nextafter(0.0055, 1)) == '0.6%'
	assert en.percent(-0.0055) == '-0.6%'
	assert de.percent(0.0055) == '0,6 %'
	assert en.percent(0.9995) == '100.0%'
	assert en.percent(1e307) == '1' + ',000'.repeat(103) + '.0%'
}

fn test_formatter_currency_percent() {
	en := new_formatter('en-US')!
	de := new_formatter('de')!
	assert en.currency(1234.5, 'USD') == '\$1,234.50'
	assert en.currency(-1234.5, 'USD') == '-\$1,234.50'
	assert de.currency(-1234.5, 'EUR') == '-1.234,50 €'
	assert en.currency(-0.001, 'USD') == '\$0.00'
	assert de.currency(1234.5, 'EUR') == '1.234,50 €'
	assert en.currency(1234.5, 'JPY') == '¥1,235'
	assert de.currency(99.99, 'CHF') == '99,99 CHF'
	assert en.currency(7.0, 'XXQ') == 'XXQ7.00', 'unknown code falls back'
	assert en.percent(0.123) == '12.3%'
	assert de.percent(0.123) == '12,3 %'
}

fn test_formatter_date() {
	en := new_formatter('en')!
	de := new_formatter('de')!
	fr := new_formatter('fr')!
	d := time.new(time.Time{
		year:  2024
		month: 3
		day:   5
	})
	assert en.date(d) == '03/05/2024'
	assert de.date(d) == '05.03.2024'
	assert fr.date(d) == '05/03/2024'
}

fn test_sort_collated() {
	mut words := ['zebra', 'äpfel', 'apple', 'Éclair', 'eagle', 'ßtreet']
	sort_collated(mut words)
	// folded keys: apfel < apple < eagle < eclair < sstreet < zebra
	assert words == ['äpfel', 'apple', 'eagle', 'Éclair', 'ßtreet', 'zebra']
	assert compare_collated('a', 'ä') < 0, 'tie breaks on byte order'
	assert compare_collated('z', 'a') > 0
	assert compare_collated('abc', 'abc') == 0
}

fn test_formatter_rounding_boundaries_and_special_values() {
	en := new_formatter('en')!
	de := new_formatter('de')!
	assert en.number(1.234499999999, 3) == '1.234'
	assert en.number(1.2345, 3) == '1.235'
	assert en.number(-1.2345, 3) == '-1.235'
	assert en.number(9.9995, 3) == '10.000'
	assert en.number(1e-300, 9) == '0.000000000'
	assert en.number(-0.0, 2) == '0.00'
	assert en.number(1e301, 2).replace(',', '') == '1' + '0'.repeat(301) + '.00'
	for x in [math.nan(), math.inf(1), math.inf(-1)] {
		assert en.number(x, 2) == x.str()
		assert de.number(x, 0) == x.str()
	}
}

fn test_collation_latin_accents_and_combining_marks() {
	assert compare_collated('Řeka', 'sea') < 0
	assert compare_collated('Ǐ', 'b') > 0
	assert compare_collated('Þing', 'zebra') < 0
	assert compare_collated('ápfel', 'apple') < 0
	assert compare_collated('ẞ', 'street') < 0
}

fn test_empty_translation_before_final_separator() {
	assert 'key' in parse_tr_text('key\n-----')
	assert parse_tr_text('key\n-----') == parse_tr_text('key\n-----\n')
}

fn test_separator_must_occupy_its_own_line() {
	assert parse_tr_text('key\nHello-----\nworld\n-----\n')['key'] == 'Hello-----\nworld'
	assert parse_tr_text('key\r\nHello\r\n-----\r\nother\r\ntext\r\n-----') == {
		'key':   'Hello'
		'other': 'text'
	}
}
