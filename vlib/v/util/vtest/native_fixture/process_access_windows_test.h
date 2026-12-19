// Win32 helper for process_access_windows_test.c.v. It is C, not V, because V would write its
// own prototypes for these advapi32 functions, which differ from <windows.h>'s. They are looked
// up at run time, since the import library of the bundled TinyCC does not list them.
#include <windows.h>

typedef BOOL(WINAPI *nf_open_process_token)(HANDLE, DWORD, PHANDLE);
typedef BOOL(WINAPI *nf_lookup_privilege_value)(LPCWSTR, LPCWSTR, PLUID);
typedef BOOL(WINAPI *nf_adjust_token_privileges)(HANDLE, BOOL, PTOKEN_PRIVILEGES, DWORD,
	PTOKEN_PRIVILEGES, PDWORD);
typedef BOOL(WINAPI *nf_initialize_acl)(PACL, DWORD, DWORD);
typedef BOOL(WINAPI *nf_initialize_security_descriptor)(PSECURITY_DESCRIPTOR, DWORD);
typedef BOOL(WINAPI *nf_set_security_descriptor_dacl)(PSECURITY_DESCRIPTOR, BOOL, PACL, BOOL);
typedef BOOL(WINAPI *nf_set_kernel_object_security)(HANDLE, SECURITY_INFORMATION,
	PSECURITY_DESCRIPTOR);

// nf_deny_open_to_this_account turns off SeDebugPrivilege in this process's token (an enabled
// one skips access checks), then gives the process `pid` an access list with no entries, so that
// this account may no longer open it. It returns 0, or the Win32 error of the call that failed.
static unsigned int nf_deny_open_to_this_account(unsigned int pid) {
	HMODULE advapi = LoadLibraryW(L"advapi32.dll");
	if (advapi == NULL) {
		return GetLastError();
	}
	nf_open_process_token open_process_token =
		(nf_open_process_token)(void *)GetProcAddress(advapi, "OpenProcessToken");
	nf_lookup_privilege_value lookup_privilege_value =
		(nf_lookup_privilege_value)(void *)GetProcAddress(advapi, "LookupPrivilegeValueW");
	nf_adjust_token_privileges adjust_token_privileges =
		(nf_adjust_token_privileges)(void *)GetProcAddress(advapi, "AdjustTokenPrivileges");
	nf_initialize_acl initialize_acl =
		(nf_initialize_acl)(void *)GetProcAddress(advapi, "InitializeAcl");
	nf_initialize_security_descriptor initialize_security_descriptor =
		(nf_initialize_security_descriptor)(void *)GetProcAddress(advapi,
			"InitializeSecurityDescriptor");
	nf_set_security_descriptor_dacl set_security_descriptor_dacl =
		(nf_set_security_descriptor_dacl)(void *)GetProcAddress(advapi,
			"SetSecurityDescriptorDacl");
	nf_set_kernel_object_security set_kernel_object_security =
		(nf_set_kernel_object_security)(void *)GetProcAddress(advapi, "SetKernelObjectSecurity");
	if (open_process_token == NULL || lookup_privilege_value == NULL
		|| adjust_token_privileges == NULL || initialize_acl == NULL
		|| initialize_security_descriptor == NULL || set_security_descriptor_dacl == NULL
		|| set_kernel_object_security == NULL) {
		DWORD missing = GetLastError();
		FreeLibrary(advapi);
		return missing;
	}
	DWORD err = ERROR_SUCCESS;
	HANDLE token;
	if (!open_process_token(GetCurrentProcess(), TOKEN_ADJUST_PRIVILEGES, &token)) {
		err = GetLastError();
		FreeLibrary(advapi);
		return err;
	}
	TOKEN_PRIVILEGES privileges;
	privileges.PrivilegeCount = 1;
	privileges.Privileges[0].Attributes = 0; // 0: disabled
	if (!lookup_privilege_value(NULL, L"SeDebugPrivilege", &privileges.Privileges[0].Luid)
		|| !adjust_token_privileges(token, FALSE, &privileges, sizeof(privileges), NULL, NULL)) {
		err = GetLastError();
	} else {
		// AdjustTokenPrivileges succeeds with ERROR_NOT_ALL_ASSIGNED for a token without the
		// privilege, which then has nothing to turn off.
		err = GetLastError();
		if (err == ERROR_NOT_ALL_ASSIGNED) {
			err = ERROR_SUCCESS;
		}
	}
	CloseHandle(token);
	if (err == ERROR_SUCCESS) {
		HANDLE process = OpenProcess(WRITE_DAC, FALSE, pid);
		if (process == NULL) {
			err = GetLastError();
		} else {
			ACL acl;
			SECURITY_DESCRIPTOR descriptor;
			if (!initialize_acl(&acl, sizeof(acl), ACL_REVISION)
				|| !initialize_security_descriptor(&descriptor, SECURITY_DESCRIPTOR_REVISION)
				|| !set_security_descriptor_dacl(&descriptor, TRUE, &acl, FALSE)
				|| !set_kernel_object_security(process, DACL_SECURITY_INFORMATION, &descriptor)) {
				err = GetLastError();
			}
			CloseHandle(process);
		}
	}
	FreeLibrary(advapi);
	return err;
}

typedef BOOL(WINAPI *nf_get_process_handle_count)(HANDLE, PDWORD);

// nf_handle_count returns the number of handles this process holds, or 0 if it cannot tell.
// The import library of the bundled TinyCC does not list GetProcessHandleCount either.
static unsigned int nf_handle_count(void) {
	nf_get_process_handle_count get_process_handle_count =
		(nf_get_process_handle_count)(void *)GetProcAddress(GetModuleHandleW(L"kernel32.dll"),
			"GetProcessHandleCount");
	DWORD count = 0;
	if (get_process_handle_count == NULL
		|| !get_process_handle_count(GetCurrentProcess(), &count)) {
		return 0;
	}
	return count;
}
