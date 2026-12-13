# net.mdns

Multicast DNS (RFC 6762) and DNS-SD (RFC 6763) responder and browser.

mDNS lets devices discover each other on a local network without a server:
queries and answers travel over multicast UDP, and services are named like
`_http._tcp.local`. The module is pure V and uses `net` for the socket.

## Advertise

```v ignore
import net.mdns

mut responder := mdns.new_responder()!
responder.add_service(mdns.Service{
	instance:  'Living room sensor'
	kind:      '_http._tcp'
	host:      'sensor-1'
	port:      8080
	addresses: ['192.168.1.42']
	txt:       {'path': '/status'}
})
responder.announce(none)!
responder.run()!
```

`run` answers queries until `stop` is called. `goodbye` withdraws the services
with TTL 0.

## Discover

```v ignore
import net.mdns
import time

services := mdns.browse('_http._tcp', mdns.BrowseOptions{
	timeout: 2 * time.second
})!
for service in services {
	println('${service.instance} at ${service.host}:${service.port}')
}
```

## Scope

The responder answers PTR, SRV, TXT and A questions, adds the related
records to answers, and honours the unicast-response bit and legacy query ids.
The browser preserves instance name capitalization and decodes both A and AAAA records.
It sends a one-shot PTR query from an ephemeral port and assembles the SRV, TXT and address records
that responders include. Name compression is decoded but not produced, which
RFC 6762 permits. Conflict resolution (probing) and IPv6 transport are not
implemented yet.
