import os
import v.pref

fn test_module_dir_defaults() {
	original := os.getenv_opt('VMODULES')
	defer {
		if value := original {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
	}
	custom := os.join_path(os.temp_dir(), 'custom_modules')
	os.setenv('VMODULES', custom, true)
	assert os.vmodules_dir() == custom
	os.unsetenv('VMODULES')
	prefs := pref.new_preferences()
	assert os.vmodules_dir() in prefs.installed_module_roots()
	$if !windows {
		if os.getuid() == 0 {
			assert os.vmodules_dir() == '/var/lib/v/vmodules'
			return
		}
	}
	home := os.home_dir()
	base := if os.is_dir(home) { home } else { os.vtmp_dir() }
	assert os.vmodules_dir() == os.join_path(base, '.vmodules')
}
