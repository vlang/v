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
