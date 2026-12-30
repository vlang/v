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
