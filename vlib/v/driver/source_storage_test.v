module driver

import v.parser
import v.pref

fn test_parser_source_owner_releases_nested_invocations() {
	mut first := parser.Parser.new(pref.new_preferences())
	mut first_owner := track_parser_sources(first)
	mut second := parser.Parser.new(pref.new_preferences())
	mut second_owner := track_parser_sources(second)
	first.a.source_texts[0] = 'first borrowed source'
	second.a.source_texts[0] = 'second borrowed source'
	second_owner.release()
	assert second.a.source_texts.len == 0
	assert first.a.source_texts.len == 1
	assert active_parser_sources == first_owner
	first_owner.release()
	assert first.a.source_texts.len == 0
	assert isnil(active_parser_sources)
	first_owner.release()
}

fn test_exit_handler_releases_sources_when_driver_defers_are_skipped() {
	mut p := parser.Parser.new(pref.new_preferences())
	track_parser_sources(p)
	p.a.source_texts[0] = 'borrowed source'
	release_parser_sources_at_exit()
	assert p.a.source_texts.len == 0
	assert isnil(active_parser_sources)
	release_parser_sources_at_exit()
}

fn test_exit_handler_leaves_another_threads_sources_alive() {
	mut p := parser.Parser.new(pref.new_preferences())
	mut owner := track_parser_sources(p)
	p.a.source_texts[0] = 'borrowed source'
	worker := spawn release_parser_sources_at_exit()
	worker.wait()
	assert p.a.source_texts.len == 1
	assert active_parser_sources == owner
	owner.release()
	assert p.a.source_texts.len == 0
	assert isnil(active_parser_sources)
}
