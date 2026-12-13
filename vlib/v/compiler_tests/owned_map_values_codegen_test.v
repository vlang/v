// vtest ownership
import os
import v.cmdexec
import v.tempname

fn test_owned_map_delete_snapshots_and_drops_the_stored_value() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_owned_map_delete_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_owned_map_delete_input.v')
	os.write_file(source,
		"fn main() {\n\tmut values := map[string][]string{}\n\tvalues['letters'] = ['a', 'b']\n\tvalues.delete('letters')\n\tassert values.len == 0\n\tprintln('ok')\n}\n")!
	out := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'run', source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert out.exit_code == 0, out.output
	assert out.output.split_into_lines().contains('ok'), out.output
}

fn test_owned_map_or_values_acquire_independent_storage() {
	root := os.join_path(os.vtmp_dir(), 'owned_map_or_value_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[has_globals]
module main

__global next_id = 0
__global clones = 0
__global drops = map[int]bool{}
__global keys = 0
__global fallbacks = 0

struct Entry implements IClone, Drop {
 id int
mut:
 text string
}

fn fresh(text string) Entry {
 next_id++
 return Entry{id: next_id, text: text}
}

fn (entry &Entry) clone() Entry {
 clones++
 return fresh(entry.text.clone())
}

fn (mut entry Entry) drop() {
 assert !drops[entry.id], "entry dropped twice"
 drops[entry.id] = true
 entry.text = ""
}

fn key() string {
 keys++
 return "found".repeat(1)
}

fn fallback() []Entry {
 fallbacks++
 return []Entry{}
}

struct Builder {
mut:
 entries map[string][]Entry
}

fn (mut builder Builder) add(text string) {
 name := key()
 mut items := builder.entries[name] or { fallback() }
 items << fresh(text)
 builder.entries[name] = items
}

fn retained(entries &map[string][]Entry) []Entry {
 return entries[key()] or { fallback() }
}

fn byte_copy(entries &map[string][]u8) []u8 {
 return entries["found"] or { []u8{} }
}

fn move_indexed() string {
 mut entries := {"found": "moved".to_owned()}
 address := unsafe { uint(entries["found"].str) }
 item := entries["found"] or { "fallback".to_owned() }
 assert unsafe { uint(item.str) } == address
 return item
}

fn optional_copy(entries &map[string]?[]u8, name string) []u8 {
 return entries[name] or { byte_fallback() }
}

fn optional_first(entries &map[string]?[]u8) u8 {
 value := entries["found"] or { panic("expected original") }
 return value[0]
}

fn byte_fallback() []u8 {
 fallbacks++
 return [u8(9)]
}

struct Bytes {
mut:
 value []u8
}

type TextKey = string
type FixedTextKey = [1]TextKey
type NestedTextKey = [1]FixedTextKey

fn verify_runtime_key_cleanup() {
 before := drops.len
 {
  mut values := map[[1]string]Entry{}
  values[["fixed".to_owned()]!] = fresh("fixed owner".repeat(1))
  assert values[["fixed"]!].text == "fixed owner"
 }
 assert drops.len == before + 1
 {
  mut values := map[NestedTextKey]Entry{}
  nested_key := NestedTextKey([[TextKey("nested".to_owned())]!]!)
  values[nested_key] = fresh("nested owner".repeat(1))
  assert values[NestedTextKey([[TextKey("nested")]!]!)].text == "nested owner"
 }
 assert drops.len == before + 2
 {
  mut values := map[TextKey]Entry{}
  values[TextKey("alias".to_owned())] = fresh("alias owner".repeat(1))
  assert values[TextKey("alias")].text == "alias owner"
 }
 assert drops.len == before + 3
 assert drops.len == next_id
}

fn verify_cleanup_scopes() {
 before := drops.len
 {
  mut values := {"found": [u8(1)]}
  values["found"] = [u8(2)]
  assert values["found"][0] == 2
 }
 {
  entry := fresh("after value replacement".repeat(1))
  assert entry.text == "after value replacement"
 }
 assert drops.len == before + 1
 {
  mut values := map[[1]string][]u8{}
  name := ["found".to_owned()]!
  values[name] = [u8(1)]
  values[["found".to_owned()]!] = [u8(2)]
  assert values[["found"]!][0] == 2
 }
 {
  entry := fresh("after key cleanup".repeat(1))
  assert entry.text == "after key cleanup"
 }
 assert drops.len == before + 2
 {
  mut values := map[[1]string]Bytes{}
  values[["found".to_owned()]!].value = [u8(1)]
  values[["found".to_owned()]!].value = [u8(2)]
  assert values[["found"]!].value[0] == 2
 }
 {
  entry := fresh("after field cleanup".repeat(1))
  assert entry.text == "after field cleanup"
 }
 assert drops.len == before + 3
 assert drops.len == next_id
}

fn main() {
 {
  mut builder := Builder{entries: map[string][]Entry{}}
  builder.add("first".repeat(1))
  assert clones == 0
  assert drops.len == 0
  builder.add("second".repeat(1))
  assert clones == 1
  assert drops.len == 1
  builder.add("third".repeat(1))
  assert clones == 3
  assert drops.len == 3
  assert keys == 3
  assert fallbacks == 1
  mut copied := retained(&builder.entries)
  assert keys == 4
  assert fallbacks == 1
  assert clones == 6
  assert copied.len == 3
  assert copied[0].text == "first"
  assert copied[1].text == "second"
  assert copied[2].text == "third"
  assert unsafe { uint(copied.data) != uint(builder.entries["found"].data) }
  copied[0].text = "changed".repeat(1)
  assert builder.entries["found"][0].text == "first"
  drop_owned(copied)
  assert drops.len == 6
 }
 assert drops.len == 9
 assert drops.len == next_id
 {
  bytes := {"found": [u8(1), 2, 3]}
  mut copied := byte_copy(&bytes)
  assert unsafe { uint(copied.data) != uint(bytes["found"].data) }
  copied[0] = 4
  assert bytes["found"] == [u8(1), 2, 3]
 }
 {
  before := clones
  moved := move_indexed()
  assert moved == "moved"
  assert clones == before
 }
 assert drops.len == next_id
 assert fallbacks == 1
 {
  mut entries := map[string]?[]u8{}
  entries["found"] = [u8(1), 2, 3]
  entries["none"] = none
  mut found := optional_copy(&entries, "found")
  found[0] = 8
  assert optional_first(&entries) == 1
  assert fallbacks == 1
  missing := optional_copy(&entries, "missing")
  assert missing == [u8(9)]
  assert fallbacks == 2
  absent := optional_copy(&entries, "none")
  assert absent == [u8(9)]
  assert fallbacks == 3
 }
 verify_cleanup_scopes()
 verify_runtime_key_cleanup()
 println("ok")
}
')!
	for mode in ['-no-parallel', ''] {
		for gc_mode in ['vgc', 'none'] {
			output := os.join_path(root, 'program_${if mode.len > 0 { 'serial' } else { 'parallel' }}_${gc_mode}')
			compile := os.execute('${os.quoted_path(@VEXE)} -no-memory-limit -nocache -ownership -cc clang ${mode} -gc ${gc_mode} -no-prealloc -o ${os.quoted_path(output)} ${os.quoted_path(source)}')
			assert compile.exit_code == 0, '${mode} ${gc_mode}: ${compile.output}'
			run := os.execute(os.quoted_path(output))
			assert run.exit_code == 0, '${mode} ${gc_mode}: ${run.output}'
			assert run.output.trim_space() == 'ok', run.output
		}
	}
}
