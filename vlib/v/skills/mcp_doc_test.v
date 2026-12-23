import json2 as json
import os

fn call_language_doc(arguments string) !map[string]json.Any {
	mut process := os.new_process(@VEXE)
	process.set_args(['-no-prod-options', 'mcp', 'call', '--tool', 'v_doc', '--json', arguments,
		'--stdio', '--', @VEXE, '-no-prod-options', 'mcp', 'serve', '--read-only'])
	process.set_redirect_stdio()
	process.run()
	output := process.stdout_slurp()
	errors := process.stderr_slurp()
	process.wait()
	process.close()
	assert process.code == 0, errors
	payload := json.decode[string](output.trim_space())!
	return json.decode[map[string]json.Any](payload)!
}

fn test_mcp_doc_search_and_open() {
	page := call_language_doc('{"query":"defer"}')!
	hit := page['matches']!.as_array()[0].as_map()
	assert hit['excerpt']!.str() != ''
	line := hit['line']!.int()
	section := call_language_doc('{"line":${line}}')!
	assert section['text']!.str().starts_with('### Defer\n')
}
