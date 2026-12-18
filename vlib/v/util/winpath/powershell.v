// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module winpath

import os

// find_powershell gives the absolute path of the PowerShell to run scripts with: `powershell.exe`
// (Windows PowerShell), or `pwsh.exe` (PowerShell 7) when PATH has no `powershell.exe`. `makev.bat`
// looks for them in the same order. It returns an error when PATH has neither.
pub fn find_powershell() !string {
	return os.find_abs_path_of_executable('powershell.exe') or {
		os.find_abs_path_of_executable('pwsh.exe') or {
			return error('neither powershell.exe nor pwsh.exe was found on PATH')
		}
	}
}
