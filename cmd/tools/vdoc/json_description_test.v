module main

import document as doc
import json2

fn test_json_module_description_preserves_literal_backslashes() ! {
	vd := VDoc{
		cfg: Config{
			include_comments: true
		}
	}
	description := r'Module a matches "\d+" in C:\new.'
	d := doc.Doc{
		head: doc.DocNode{
			name:     'a'
			comments: [doc.DocComment{
				text: description
			}]
		}
	}
	output := json2.decode[map[string]json2.Any](vd.gen_json(d))!
	value := output['description'] or { return error('missing description') }
	assert value.str().trim_space() == description
}
