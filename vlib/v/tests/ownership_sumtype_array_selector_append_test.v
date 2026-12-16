// vtest vflags: -d ownership -gc none

struct Node {
mut:
	content []Content
}

struct Text {}

type Content = Node | Text

fn test_nested_sumtype_array_selector_append() {
	mut body := Node{}
	body.content << Node{}
	body.content[0].content << Node{}
	assert body.content.len == 1
	assert body.content[0].content.len == 1
}
