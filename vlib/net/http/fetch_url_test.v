module http

fn test_fetch_keeps_single_character_query_when_adding_params() ! {
	url := build_url_from_fetch(FetchConfig{
		url:    'https://example.org/path?a'
		params: {
			'b': '1'
		}
	})!
	assert url == 'https://example.org/path?a&b=1'
}

fn test_fetch_escapes_params() ! {
	url := build_url_from_fetch(FetchConfig{
		url:    'https://example.org/search?a=%26'
		params: {
			'q':   'a&admin=1 #2'
			'k=y': 'ü'
		}
	})!
	assert url == 'https://example.org/search?a=%26&q=a%26admin%3D1+%232&k%3Dy=%C3%BC'
}
