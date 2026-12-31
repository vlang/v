# net.http.file

`file.serve` serves static files from its configured `folder`.
Requests may access that folder and its descendants after resolving the requested path.
Paths outside the folder return HTTP 403, including sibling folders with a shared name prefix
and symlinks whose targets are outside the served folder.
Symlinks that resolve inside the folder remain accessible.
The same containment check applies to the configured index file for directory requests.

Directory URLs that serve an index or listing redirect to a trailing slash and retain the query.
Path decoding keeps literal plus signs and encoded question marks in file names.
With `filter_myexe` enabled, listings omit only the server executable in its own directory.
