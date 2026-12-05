module embed_file

import os

@[manualfree]
fn test_runtime_reload_keeps_payload_and_releases_lookup_path() {
	previous := os.getenv_opt('V_RESOURCE_PATH')
	defer {
		if value := previous {
			os.setenv('V_RESOURCE_PATH', value, true)
			unsafe { value.free() }
		} else {
			os.unsetenv('V_RESOURCE_PATH')
		}
	}
	root := os.join_path(@DIR, 'tests')
	defer { unsafe { root.free() } }
	assert os.setenv('V_RESOURCE_PATH', root, true) == 0
	absolute := os.join_path(root, 'a.txt')
	defer { unsafe { absolute.free() } }
	missing := 'v_missing_embed_resource_${os.getpid()}'
	defer { unsafe { missing.free() } }
	mut direct := EmbedFileData{
		path:  'a.txt'
		apath: missing.clone()
		len:   1
	}
	defer { unsafe { direct.free() } }
	mut fallback := EmbedFileData{
		path:  missing.clone()
		apath: absolute.clone()
		len:   100
	}
	defer { unsafe { fallback.free() } }
	files := [&direct, &fallback]
	defer { unsafe { files.free() } }
	for file in files {
		data := file.data()
		assert file.len == 5
		assert unsafe { data[0] } == `t`
		assert unsafe { data[4] } == `\n`
		assert file.data() == data
	}
}
