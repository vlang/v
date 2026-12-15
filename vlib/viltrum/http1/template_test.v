module http1

struct TRow {
	id      int
	message string
}

struct TPage {
	title string
	rows  []TRow
	admin bool
	tags  []string
	owner TRow
	count u8
}

fn page_of(src string, p TPage) string {
	t := parse_template(src) or { panic(err) }
	mut out := []u8{}
	t.render(mut out, p)
	return out.bytestr()
}

const tricky = '<b>"Tom" & \'Jerry\'</b>'

fn test_fields_are_escaped_unless_raw() {
	p := TPage{
		title: tricky
	}
	assert page_of('{{title}}', p) == '&lt;b&gt;&#34;Tom&#34; &amp; &#39;Jerry&#39;&lt;/b&gt;'
	assert page_of('{{{title}}}|{{& title}}', p) == tricky + '|' + tricky
	assert page_of('a{{! not shown }}b{{ missing }}c', p) == 'abc'
}

fn test_sections_loop_and_test() {
	p := TPage{
		rows:  [TRow{1, 'x<y'}, TRow{2, 'z'}]
		admin: true
		tags:  ['a', 'b&c']
		owner: TRow{7, 'me'}
		count: 3
	}
	src := '<ul>
{{#rows}}
  <li>{{id}}: {{message}}</li>
{{/rows}}
</ul>
{{#admin}}admin{{/admin}}{{^admin}}user{{/admin}}
{{#tags}}[{{.}}]{{/tags}}{{^rows}}none{{/rows}}
{{#owner}}{{id}}={{message}}{{/owner}} {{count}}'
	assert page_of(src, p) == '<ul>
  <li>1: x&lt;y</li>
  <li>2: z</li>
</ul>
admin
[a][b&amp;c]
7=me 3'
	assert page_of('{{^rows}}none{{/rows}}{{#admin}}x{{/admin}}', TPage{}) == 'none'
}

fn test_bad_templates_fail_to_parse() {
	for src in ['{{#rows}}', '{{/rows}}', '{{#a}}{{/b}}', '{{title', '{{}}'] {
		if _ := parse_template(src) {
			assert false, src
		}
	}
}

// A page renders without allocating once the buffer has grown.
fn test_render_does_not_allocate() {
	t := parse_template('{{#rows}}<tr><td>{{id}}</td><td>{{message}}</td></tr>{{/rows}}') or {
		panic(err)
	}
	mut rows := []TRow{}
	for k in 0 .. 200 {
		rows << TRow{k, 'a & b < "c"'}
	}
	p := TPage{
		rows: rows
	}
	mut out := []u8{cap: 64 * 1024}
	t.render(mut out, p)
	before := gc_heap_usage().bytes_since_gc
	for _ in 0 .. 100 {
		unsafe {
			out.len = 0
		}
		t.render(mut out, p)
	}
	assert gc_heap_usage().bytes_since_gc == before
	assert out.len > 200 * 40
}
