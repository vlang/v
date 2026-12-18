module tmpl_html

import x.templating.html

pub struct Card {
pub:
	name string
}

@[params]
pub struct Opts {
pub:
	title string
}

pub struct Page {
pub:
	title string
}

@[params]
pub struct Layout {
pub:
	title   string
	content html.Html
	sidebar ?html.Html
}

pub struct OptionalLayout {
pub:
	sidebar ?html.Html
}
