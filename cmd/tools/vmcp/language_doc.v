module main

import json2 as json
import math
import os

fn spec_doc() ToolSpec {
	return read_only_spec('v_doc', 'Search V language docs by query or open one result by line.',
		input_schema([], {
			'query':  SchemaProperty{ kind: 'string', description: 'Literal text.' }
			'line':   SchemaProperty{ kind: 'integer', description: 'Heading line from search.' }
			'offset': SchemaProperty{ kind: 'integer', description: 'Matches to skip.' }
		}), tool_doc)
}

struct DocHit {
	line    int
	title   string
	excerpt string
}

struct DocPage {
	matches []DocHit
	total   int
}

struct DocSection {
	line int
	text string
}

fn tool_doc(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	query := args.text('query', '').trim_space().to_lower_ascii()
	line := args.int('line', 0)
	if (args.has('line') && (line < 1 || args.has('query'))) || (line == 0 && query == '') {
		return error_json('Supply a nonempty query or a positive heading line.')
	}
	lines := os.read_lines(os.join_path(docs_root(ws), 'docs.md')) or {
		return error_json(err.msg())
	}
	starts := doc_headings(lines)
	mut titles := []DocHit{}
	mut bodies := []DocHit{}
	for i, start in starts {
		end := if i + 1 < starts.len { starts[i + 1] } else { lines.len }
		if line > 0 {
			if start + 1 == line {
				return json.encode(DocSection{ line: line, text: lines[start..end].join('\n') })
			}
			continue
		}
		title := lines[start].trim_left('# ')
		if title.to_lower_ascii().contains(query) {
			titles << DocHit{ line: start + 1, title: title, excerpt: doc_excerpt(lines[start + 1..end].join('\n').trim_space(), 0) }
			continue
		}
		for j in start + 1 .. end {
			if pos := lines[j].to_lower_ascii().index(query) {
				bodies << DocHit{ line: start + 1, title: title, excerpt: doc_excerpt(lines[j], pos) }
				break
			}
		}
	}
	if line > 0 {
		return error_json('No language reference heading at line ${line}.')
	}
	titles << bodies
	offset := math.min(math.max(args.int('offset', 0), 0), titles.len)
	return json.encode(DocPage{ matches: titles[offset..math.min(offset + 5, titles.len)].clone(), total: titles.len })
}

// Headings inside fenced examples are part of the example.
fn doc_headings(lines []string) []int {
	mut starts := []int{}
	mut fence := ''
	for i, raw in lines {
		s := raw.trim_space()
		if fence != '' {
			if s.starts_with(fence) && s.trim_left(fence) == '' {
				fence = ''
			}
			continue
		}
		if s.starts_with('```') || s.starts_with('~~~') {
			fence = s[..s.len - s.trim_left(s[..1]).len]
			continue
		}
		if s.starts_with('#') {
			level := s.len - s.trim_left('#').len
			if level <= 6 && s[level..].starts_with(' ') {
				starts << i
			}
		}
	}
	return starts
}

fn doc_excerpt(s string, pos int) string {
	index := s[..pos].runes().len
	runes := s.runes()
	start := math.max(0, index - 60)
	return runes[start..math.min(start + 200, runes.len)].string().trim_space()
}
