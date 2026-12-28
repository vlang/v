# browser.fs

Filesystem helpers for browser and native V code.

## Implemented

| API | Use |
| --- | --- |
| OPFS (`opfs_*`) | Primary app storage; fast and origin-private |
| `MemoryFileSystem` | Native VFS for tests, build pipelines, and fallback |

OPFS is asynchronous on the main thread and has synchronous access handles in workers.
The `opfs_*` functions return the browser promise as `JS.Any`; use `opfs_then_text`,
`opfs_then_bool`, or `opfs_then_done` for callbacks.

## Not implemented yet

- IndexedDB backend
- Cache Storage backend
- File System Access backend (user-visible import/export; Chromium-only)
- Synchronous worker-side OPFS access handles

The legacy sandboxed FileSystem API (`webkitRequestFileSystem`) is not supported: its
standardization was abandoned in 2012. Use OPFS plus File System Access instead.

## Native

`MemoryFileSystem` is a small synchronous VFS. Directories are implied by file paths.
