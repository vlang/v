# net.mqtt

MQTT 3.1.1 and 5.0 codec and client.

MQTT is the publish/subscribe protocol most IoT devices use. A broker
decouples publishers from subscribers, and the compact binary packets fit
constrained links. This module has no C dependency: the packet codec is pure V,
and the client runs over any `net.Connection`, so the same code works over TCP,
TLS (`net.ssl`), or a Unix socket.

## Client

```v ignore
import net
import net.mqtt
import time

mut client := mqtt.dial_tcp('broker.local:1883', mqtt.ClientOptions{
	connect: mqtt.ConnectOptions{
		client_id:  'sensor-1'
		keep_alive: 30 * time.second
	}
	on_message: fn (topic string, payload []u8) {
		println('${topic}: ${payload.bytestr()}')
	}
})!
client.subscribe_topics(['site/+/temperature'], .at_least_once)!
client.publish_string('site/boiler/temperature', '21.5', .at_least_once, false)!
client.disconnect()!
```

TLS uses the same client: build the connection with `net.ssl` and pass it to
`mqtt.new_client`.

## Home Assistant discovery

`DiscoveryConfig` describes one Home Assistant entity. `publish_discovery`
sends its JSON payload retained at QoS 1 to
`homeassistant/<component>/[<node_id>/]<object_id>/config`, so Home Assistant
creates or updates the entity as soon as it subscribes. Use a nonempty object ID.
Neither ID may contain a slash, a wildcard or a NUL byte. The method `remove_discovery`
sends an empty retained payload to delete it again.

```v ignore
import net.mqtt

mut client := mqtt.dial_tcp('broker.local:1883', mqtt.ClientOptions{
	connect: mqtt.ConnectOptions{
		client_id: 'living-room'
	}
})!
config := mqtt.DiscoveryConfig{
	component:  .sensor
	object_id:  'temperature'
	name:       'Living room temperature'
	unique_id:  'living_room_temperature'
	state_topic: 'home/living_room/temperature/state'
	device_class: 'temperature'
	unit_of_measurement: '°C'
	device:     mqtt.DeviceInfo{
		identifiers: ['living-room-sensor']
		name:        'Living room sensor'
		manufacturer: 'Acme'
	}
}
client.publish_discovery(config)!
client.publish_state(config, '21.5')!
client.remove_discovery(config)!
```

Empty fields are left out of the payload, `extra` merges additional keys, and
`publish_state`/`publish_command` write to the configured state and command
topics.

## Codec

`encode` and `decode` (or `decode_with_version` for MQTT 5) convert whole
control packets, which is enough to write a broker or a custom transport:

```v ignore
packet := mqtt.Packet(mqtt.Publish{
	topic:   'a/b'
	payload: 'hello'.bytes()
	qos:     .at_least_once
	packet_id: 1
})
bytes := packet.encode(.v3_1_1)!
decoded := mqtt.decode_with_version(bytes, .v3_1_1)!
```

## Scope

The client handles CONNECT, PUBLISH (QoS 0, 1 and 2 in both directions),
SUBSCRIBE, UNSUBSCRIBE, PINGREQ/PINGRESP and DISCONNECT, with MQTT 5 properties
preserved by the codec. Binary properties can contain arbitrary bytes. MQTT 5 subscription
options require version 5. Acknowledgements must match the packet identifier and type.
The client releases pending operations on disconnect. Automatic reconnection, a broker and
topic alias negotiation are outside the scope of this client.
