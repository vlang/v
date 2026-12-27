module main

import document as doc
import x.markdown

fn test_ordered_doc_list_preserves_two_digit_items() {
	comments := [doc.DocComment{
		text: 'steps does the work.\n9. nine\n10. ten\n11. eleven'
	}]
	merged := doc.merge_doc_comments(comments)
	assert merged.contains('9. nine\n10. ten\n11. eleven')
	mut renderer := markdown.HTMLRenderer{
		opts: markdown.Options{}
	}
	output := markdown.render(prepare_markdown_for_html(merged), mut renderer)
	assert output.contains('<li>nine</li>')
	assert output.contains('<li>ten</li>')
	assert output.contains('<li>eleven</li>')
	assert !blockquote_line_needs_hard_break('> 9. nine', '> 10. ten')
}
