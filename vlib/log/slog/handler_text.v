// TextHandler writes records in the traditional human readable log format.
// With no attributes it emits exactly the same bytes as the legacy Log methods.
module slog

import context
import io
import time

// TextHandler renders records as plain text.
pub struct TextHandler {
	cfg HandlerConfig
}

// new_text_handler returns a text handler writing to 'writer'.
pub fn new_text_handler(writer io.Writer, opts HandlerOptions) &TextHandler {
	return &TextHandler{
		cfg: make_config(make_shared(writer, opts, opts.level))
	}
}

// new_text_handler_var returns a text handler whose level can be changed at
// runtime through 'level_var'.
pub fn new_text_handler_var(writer io.Writer, opts HandlerOptions, level_var &LevelVar) &TextHandler {
	mut s := make_shared(writer, opts, level_var.get())
	s.level_var = level_var
	return &TextHandler{ cfg: make_config(s) }
}

pub fn (h &TextHandler) enabled(level Level) bool {
	return h.cfg.enabled(level)
}

pub fn (h &TextHandler) handle(ctx context.Context, r Record) ! {
	// ReplaceAttr is user code: run it before taking the handler lock so a
	// callback that logs re-entrantly cannot deadlock.
	batches := h.cfg.replaced_batches(r)
	h.render_and_write(r, batches)
}

// render_and_write formats the record and writes it while holding the shared
// handler lock, so loggers sharing one writer cannot interleave their output.
// ReplaceAttr callbacks already ran in handle, outside the lock.
fn (h &TextHandler) render_and_write(r Record, batches []AttrBatch) {
	mut s := h.cfg.st
	s.mu.lock()
	defer { s.mu.unlock() }

	s.buf.clear()
	opts := s.opts
	now := r.timestamp(opts.local_time)
	if timestamp_direct_supported(opts.time_format) {
		append_timestamp(mut s.buf, now, opts.time_format, opts.local_time)
	} else {
		append_str(mut s.buf, format_time(now, opts.time_format, opts.custom_time_format))
	}
	append_byte(mut s.buf, ' ')
	append_byte(mut s.buf, '[')
	mut idx := int(r.level)
	if idx < 0 || idx >= s.tags.len {
		idx = int(Level.info)
	}
	append_str(mut s.buf, s.tags[idx])
	append_byte(mut s.buf, ']')
	append_byte(mut s.buf, ' ')
	append_str(mut s.buf, r.msg)

	has_logger := r.logger != ''
	if has_logger {
		append_str(mut s.buf, ' logger=')
		append_str(mut s.buf, r.logger)
	}

	has_source := opts.add_source && r.source != none
	if opts.add_source {
		if src := r.source {
			append_str(mut s.buf, ' source=')
			append_str(mut s.buf, src.file)
			append_byte(mut s.buf, ':')
			append_str(mut s.buf, src.line.str())
		}
	}

	for b in batches {
		for a in b.attrs {
			if !is_reserved_key(b.groups, a.key, has_source, has_logger) {
				append_attr(mut s.buf, b.groups, a)
			}
		}
	}
	append_byte(mut s.buf, '\n')
	s.writer.write(s.buf) or {}
}

pub fn (h &TextHandler) set_level(level Level) {
	h.cfg.set_level(level)
}

pub fn (h &TextHandler) with_attrs(attrs []Attr) Handler {
	return &TextHandler{
		cfg: h.cfg.with_attrs(attrs)
	}
}

pub fn (h &TextHandler) with_group(name string) Handler {
	return &TextHandler{
		cfg: h.cfg.with_group(name)
	}
}

fn append_attr(mut buf []u8, groups []string, a Attr) {
	append_byte(mut buf, ' ')
	for g in groups {
		append_str(mut buf, g)
		append_byte(mut buf, '.')
	}
	append_str(mut buf, a.key)
	append_byte(mut buf, '=')
	append_str(mut buf, value_str(a.value))
}

fn value_str(v Value) string {
	return match v {
		string {
			v
		}
		i64 {
			v.str()
		}
		f64 {
			v.str()
		}
		bool {
			v.str()
		}
		time.Time {
			v.format_rfc3339_micro()
		}
		[]Attr {
			mut out := ''
			for a in v {
				out += '${a.key}=${value_str(a.value)} '
			}
			out.trim_space()
		}
	}
}
