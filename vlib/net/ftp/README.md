## Description

`net.ftp` is a small FTP client. `ftp.new()` creates an `FTP` client, and the
session is driven by `connect(address)` (taking `host:port`), `login(user,
password)`, `pwd()`, `cd(dir)`, `dir()` (listing entries), `get(file)` (file
contents) and `close()`. Every operation can return an error.

```v
import net.ftp

fn main() {
	mut client := ftp.new()
	client.connect('ftp.example.com:21') or { panic(err) }
	client.login('user', 'password') or { panic(err) }
	println(client.pwd() or { panic(err) })
	files := client.dir() or { panic(err) }
	println(files)
	client.close() or { panic(err) }
}
```

`pwd()` expects a quoted path in a 257 reply and decodes doubled quotes. It returns an error
if the server rejects the request or omits the quoted path.

`dir()` requests names with `NLST` in ASCII mode and preserves spaces in filenames.
`get()` selects binary mode before downloading. Both operations accept a 125 or 150 preliminary
reply and require a 226 or 250 completion reply. A failed transfer returns an error.
