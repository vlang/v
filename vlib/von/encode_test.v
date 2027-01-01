module von

import os

enum VonEncodeColor {
	red  = 1
	blue = 2
}

struct VonEncodeSimple {
	label string
	count int = 5
}

struct VonEncodeInner {
	host string
	port int = 5432
}

struct VonEncodeCfg {
	name    string
	debug   bool
	count   u16
	whole   u64
	ratio   f64
	color   VonEncodeColor
	inner   VonEncodeInner
	hosts   []string
	labels  map[string]string
	opt     ?string
	skipped string @[skip]
	renamed string @[von.Von('custom_name')]
}

fn (c &VonEncodeCfg) clone() VonEncodeCfg {
	return VonEncodeCfg{
		name:    c.name.clone()
		debug:   c.debug
		count:   c.count
		whole:   c.whole
		ratio:   c.ratio
		color:   c.color
		inner:   VonEncodeInner{ host: c.inner.host.clone(), port: c.inner.port }
		hosts:   c.hosts.clone()
		labels:  c.labels.clone()
		opt:     c.opt
		skipped: c.skipped.clone()
		renamed: c.renamed.clone()
	}
}

fn (s &VonEncodeSimple) clone() VonEncodeSimple {
	return VonEncodeSimple{ label: s.label.clone(), count: s.count }
}

fn test_encode_produces_deterministic_parseable_text() {
	cfg := VonEncodeCfg{
		name:    'my-service'
		debug:   true
		count:   80
		whole:   u64(18446744073709551615)
		ratio:   0.75
		color:   .red
		inner:   VonEncodeInner{ host: 'db.local' }
		hosts:   ['localhost', '127.0.0.1']
		labels:  {
			'env':  'prod'
			'tier': 'web'
		}
		skipped: 'do not write'
		renamed: 'alias'
	}
	text := encode(cfg.clone())
	assert text.starts_with('VonEncodeCfg {')
	assert !text.contains('skipped')
	assert !text.contains('do not write')
	assert text.contains("custom_name: 'alias'")
	assert text.contains('opt:') == false
	assert text.contains("env: 'prod'")
	assert encode(cfg.clone()) == text

	decoded := decode[VonEncodeCfg](text)!
	assert decoded.name == cfg.name
	assert decoded.debug == cfg.debug
	assert decoded.count == cfg.count
	assert decoded.whole == u64(18446744073709551615)
	assert decoded.ratio == cfg.ratio
	assert decoded.color == cfg.color
	assert decoded.inner.host == 'db.local'
	assert decoded.inner.port == 5432
	assert decoded.hosts == cfg.hosts
	assert decoded.labels['env'] == 'prod'
	assert decoded.labels['tier'] == 'web'
	assert decoded.opt == none
	assert decoded.renamed == cfg.renamed
	assert encode(decoded) == text
}

fn test_encode_custom_root_and_quotes() {
	struct_cfg := VonEncodeSimple{ label: 'it\'s a "quoted" value' }
	text := encode(struct_cfg.clone(), root: 'Settings')
	assert text.starts_with('Settings {')
	decoded := decode[VonEncodeSimple](text, root: 'Settings')!
	assert decoded.label == struct_cfg.label
}

fn test_to_file_writes_valid_von() {
	dir := os.join_path(os.vtmp_dir(), '${@FN}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'cfg.von')
	cfg := VonEncodeSimple{ label: 'written', count: 12 }
	to_file(path.clone(), cfg.clone())!
	loaded := from_file[VonEncodeSimple](path.clone())!
	assert loaded.label == 'written'
	assert loaded.count == 12
	assert os.read_file(path)! == encode(cfg)
}
