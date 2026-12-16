# net.mqtt.sn

MQTT-SN (MQTT for Sensor Networks) 1.2 codec and UDP client.

MQTT-SN adapts MQTT to wireless sensor networks. It runs over UDP instead of
TCP, replaces long topic names with short topic ids, and adds gateway
discovery. This module is a submodule of `net.mqtt`: it has no C dependency,
the codec is pure V, and the client talks to a gateway through `net.UdpConn`.

## Codec

`encode` and `decode` convert whole messages. Every message type of v1.2 is
covered, including the will exchange and the update messages:

```v ignore
import net.mqtt
import net.mqtt.sn

msg := sn.Message(sn.Publish{
	flags:    sn.Flags{
		qos:           .at_least_once
		topic_id_type: .short
	}
	topic_id: sn.short_topic_id('ab')!
	msg_id:   1
	data:     'hello'.bytes()
})
bytes := msg.encode()!
decoded := sn.decode(bytes)!
```

The length field is one octet up to 255 and three octets (`0x01` plus a
big-endian `u16`) above it. `encode_length` and `decode_length` expose it for
callers that forward packets.

`sn.Flags` packs DUP, QoS (0, 1, 2, and -1 via `qos_minus_one`), Retain, Will,
CleanSession and TopicIdType. QoS values 0 to 2 use `net.mqtt.QoS`.

## Client

`Client` is synchronous: each control method sends a request and reads
datagrams until the matching response arrives. The client ignores replies with
a different message ID without resetting the timeout. Any PUBLISH received
while waiting is acknowledged and passed to the message handler.

```v ignore
import net.mqtt
import net.mqtt.sn
import time

mut client := sn.new_client(sn.ClientOptions{
	gateway: '192.168.1.10'
	port:    1883
})!
client.connect('sensor-1', true, 30 * time.second)!
client.set_message_handler(fn (p sn.Publish) {
	println('${p.topic_id}: ${p.data.bytestr()}')
})
topic_id := client.register('site/boiler/temperature')!
client.subscribe('site/boiler/temperature', .at_least_once)!
client.publish(topic_id, '21.5'.bytes(), .at_least_once, false)!
client.ping()!
client.unsubscribe_topic('site/boiler/temperature')!
client.disconnect()!
client.close()!
```

Without a configured gateway, `discover_gateway` broadcasts SEARCHGW and
returns the address from the first GWINFO. A configured gateway is also used
as the unicast target for the search, which is what most deployments want.

## Scope

The codec covers the complete v1.2 message set. The client covers CONNECT,
REGISTER, SUBSCRIBE, PUBLISH (QoS 0, 1 and 2), UNSUBSCRIBE, PINGREQ and
DISCONNECT, plus incoming PUBLISH with QoS 0, 1, 2 and -1. It does not run a
gateway, does not support the will messages from the client API (the codec
does), does not retransmit lost datagrams, and has no background receiver:
messages from the gateway are only read while a request is waiting for its
response.
