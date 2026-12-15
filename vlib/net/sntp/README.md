# net.sntp

SNTP (RFC 4330) client.

SNTP reads the wall-clock time from a server, which devices without an RTC
need for TLS certificate validation and timestamped telemetry. The packet
codec is public, so the module can also answer queries in tests or on a
gateway.

```v ignore
import net.sntp

result := sntp.query(server: 'pool.ntp.org')!
println('offset: ${result.offset}, delay: ${result.delay}')
println('server time: ${result.server_time}')
```

`Result.offset` is the server clock minus the local clock, so
`time.now().add(result.offset)` is the corrected local time. The client ignores datagrams from other
addresses or ports. The query handles
the NTP era wrap in 2036 and reports kiss-o'-death codes as errors.
