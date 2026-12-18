# web.fs

Filesystem helpers for browser and native V code.

## Browser backends

| API | Use |
| --- | --- |
| OPFS (`opfs_*`) | Primary app storage; fast and origin-private |
| IndexedDB | Fallback and metadata storage |
| Cache Storage | Static assets and offline caches |
| File System Access | Import/export of user-visible files (Chromium) |
| File API / drag and drop | Universal import path |

OPFS is asynchronous on the main thread and has synchronous access handles in workers.
The `opfs_*` functions return the browser promise as `JS.Any`; use `opfs_then_text`,
`opfs_then_bool`, or `opfs_then_done` for callbacks.

The legacy sandboxed FileSystem API (`webkitRequestFileSystem`) is not supported: its
standardization was abandoned in 2012. Use OPFS plus File System Access instead.

## Native

`MemoryFileSystem` is a small synchronous VFS for tests, build pipelines, and fallback use.
Directories are implied by file paths.
