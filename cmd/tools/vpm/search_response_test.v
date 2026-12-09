module main

fn test_extract_modules_from_search_response() {
	html := '
<a href="/packages/settings" class="navigation">Settings</a>
<a class="package-card__title" href="/packages/spytheman.vtray">vtray</a>
<a class="package-card__title hover:underline cursor-pointer" href="/packages/ui">ui</a>
<a href="/packages/markdown" class="featured package-card__title">markdown</a>
<a class="package-card__title" href="/users/spytheman">spytheman</a>
'
	assert extract_modules_from_search_response(html) == ['spytheman.vtray', 'ui', 'markdown']
}
