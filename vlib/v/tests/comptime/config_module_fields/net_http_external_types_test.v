module main

import config
import generichelper
import json2
import net.http

fn reflected_field_names[T]() []string {
	mut names := []string{}
	$for field in T.fields {
		names << field.name
	}
	return names
}

fn test_config_fields_keep_their_canonical_module_with_http_imported() {
	assert reflected_field_names[config.Cfg]() == ['name', 'n']
	cfg := json2.decode[config.Cfg]('{"name":"vails","n":3}')!
	assert cfg.name == 'vails'
	assert cfg.n == 3
	assert json2.encode(cfg).contains('"name":"vails"')
}

fn test_checked_value_reflection_survives_callee_import_alias() {
	value := config.Cfg{ name: 'canonical', n: 3 }
	assert generichelper.value_field_names(value) == ['name', 'n']
	names := generichelper.value_method_names(value)
	assert 'canonical_method' in names
	assert 'alias_method' !in names
}

fn test_request_proxy_can_be_interpolated_outside_net_http() {
	req := http.Request{}
	assert '${req.proxy}' == '&nil'
}

fn test_http_proxy_can_be_interpolated_outside_net_http() ! {
	proxy := http.new_http_proxy('http://user:pass@localhost:8888')!
	req := http.Request{
		proxy: proxy
	}
	assert '${req.proxy}' == '&http://user:pass@localhost:8888'
}

fn cookie_same_site(cookie http.Cookie) http.SameSite {
	return cookie.same_site
}

fn test_short_enum_syntax_across_module() {
	header := http.new_header_from_map({
		.content_type: 'application/json'
	})

	println(header)
	assert true
}

fn test_short_enum_syntax_in_collapsed_struct_call_across_module() {
	assert cookie_same_site(same_site: .same_site_lax_mode) == .same_site_lax_mode
}
