import veb

struct QuoteContext {
	veb.Context
}

struct QuoteApp {}

fn template_quote_greet(value string) string {
	return value
}

fn (app &QuoteApp) render(mut ctx QuoteContext) veb.Result {
	a := 'a'
	selected := 'a'
	return $veb.html('tmpl/interpolation_quotes.txt')
}

fn test_veb_template_interpolations_preserve_single_quotes() {
	app := QuoteApp{}
	mut ctx := QuoteContext{}
	app.render(mut ctx)
	assert ctx.res.body == "<div>a b</div>\n<div>x</div>\n<div>} {</div>\n<div>can't</div>\n"
}

fn test_template_interpolations_preserve_single_quotes() {
	a := 'a'
	selected := 'a'
	result := $tmpl('tmpl/interpolation_quotes.txt')
	assert result == "<div>a b</div>\n<div>x</div>\n<div>} {</div>\n<div>can't</div>\n"
}
