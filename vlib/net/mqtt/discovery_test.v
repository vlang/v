module mqtt

import json2
import net
import time

fn test_component_names() {
	assert Component.binary_sensor.str() == 'binary_sensor'
	assert Component.alarm_control_panel.str() == 'alarm_control_panel'
	assert Component.water_heater.str() == 'water_heater'
}

fn test_discovery_topic_with_node_id() {
	d := DiscoveryConfig{
		component: .light
		node_id:   'node-1'
		object_id: 'kitchen_light'
	}
	assert d.topic() == 'homeassistant/light/node-1/kitchen_light/config'
}

fn test_discovery_topic_without_node_id() {
	d := DiscoveryConfig{
		component: .sensor
		object_id: 'living_room_temperature'
	}
	assert d.topic() == 'homeassistant/sensor/living_room_temperature/config'
}

fn test_discovery_payload_golden() ! {
	d := DiscoveryConfig{
		component:           .sensor
		object_id:           'living_room_temperature'
		name:                'Living room temperature'
		unique_id:           'living_room_temperature'
		device_class:        'temperature'
		unit_of_measurement: '°C'
		state_topic:         'home/living_room/temperature/state'
		availability_topic:  'home/status'
		state_class:         'measurement'
		device:              DeviceInfo{
			identifiers:    ['ha-discovery-1']
			name:           'Living room sensor'
			manufacturer:   'Acme'
			model:          'TH-1'
			sw_version:     '1.2.3'
			suggested_area: 'Living room'
		}
		extra:               {
			'expire_after': '60'
		}
	}
	decoded := json2.decode[map[string]json2.Any](d.payload()!)!
	mut got := map[string]string{}
	for key, value in decoded {
		if value is string {
			got[key] = value
		}
	}
	expected := {
		'name':                'Living room temperature'
		'unique_id':           'living_room_temperature'
		'device_class':        'temperature'
		'unit_of_measurement': '°C'
		'state_topic':         'home/living_room/temperature/state'
		'availability_topic':  'home/status'
		'state_class':         'measurement'
		'payload_on':          'ON'
		'payload_off':         'OFF'
		'expire_after':        '60'
	}
	assert got == expected
	device := json2.decode[DeviceInfo](json2.encode(decoded['dev']!))!
	assert device.identifiers == ['ha-discovery-1']
	assert device.name == 'Living room sensor'
	assert device.manufacturer == 'Acme'
	assert device.model == 'TH-1'
	assert device.sw_version == '1.2.3'
	assert device.suggested_area == 'Living room'
	for omitted in ['icon', 'command_topic', 'json_attributes_topic', 'node_id'] {
		assert omitted !in decoded
	}
}

fn test_discovery_payload_without_device() ! {
	plain := json2.decode[map[string]json2.Any](DiscoveryConfig{
		component: .switch
		object_id: 'relay'
	}.payload()!)!
	assert 'dev' !in plain
	assert plain['payload_on']!.str() == 'ON'
	assert plain['payload_off']!.str() == 'OFF'
}

fn test_discovery_payload_requires_object_id() {
	DiscoveryConfig{}.payload() or {
		assert err.msg().contains('object_id')
		return
	}
	assert false, 'expected an error'
}

// CapturedPublish is one PUBLISH received by the test broker.
struct CapturedPublish {
	topic   string
	payload string
	qos     QoS
	retain  bool
}

// discovery_broker is a minimal single-connection MQTT broker: it answers the
// handshake and records every PUBLISH it receives.
fn discovery_broker(mut conn net.Connection, captured chan CapturedPublish) ! {
	mut version := ProtocolVersion.v3_1_1
	for {
		p := read_packet_from(mut conn, version)!
		match p {
			Connect {
				version = p.options.version
				write_all(mut conn, Packet(ConnAck{}).encode(version)!)!
			}
			Publish {
				captured <- CapturedPublish{
					topic:   p.topic
					payload: p.payload.bytestr()
					qos:     p.qos
					retain:  p.retain
				}
				if p.qos == .at_least_once {
					write_all(mut conn, Packet(PubAck{
						packet_id: p.packet_id
					}).encode(version)!)!
				}
			}
			PingReq {
				write_all(mut conn, Packet(PingResp{}).encode(version)!)!
			}
			Disconnect {
				return
			}
			else {}
		}
	}
}

fn discovery_broker_loop(mut listener net.TcpListener, captured chan CapturedPublish) {
	mut conn := listener.accept() or { return }
	discovery_broker(mut conn, captured) or {}
	conn.close() or {}
}

// start_discovery_broker listens on an ephemeral port and returns it.
fn start_discovery_broker(captured chan CapturedPublish) !int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.str().all_after_last(':').int()
	spawn discovery_broker_loop(mut listener, captured)
	return port
}

// receive_publish waits for the broker to capture one PUBLISH.
fn receive_publish(captured chan CapturedPublish) !CapturedPublish {
	select {
		p := <-captured {
			return p
		}
		5 * time.second {
			return error('mqtt: no publish received')
		}
	}
	return error('mqtt: no publish received')
}

fn test_publish_and_remove_discovery_retained() ! {
	captured := chan CapturedPublish{cap: 10}
	port := start_discovery_broker(captured)!
	mut client := dial_tcp('127.0.0.1:${port}', ClientOptions{
		connect: ConnectOptions{
			client_id:  'discovery-client'
			keep_alive: 30 * time.second
		}
	})!
	d := DiscoveryConfig{
		component:   .sensor
		object_id:   'temperature'
		node_id:     'node-1'
		name:        'Temperature'
		state_topic: 'home/node-1/temperature/state'
	}
	client.publish_discovery(d)!
	first := receive_publish(captured)!
	assert first.retain
	assert first.qos == .at_least_once
	assert first.topic == 'homeassistant/sensor/node-1/temperature/config'
	assert json2.decode[map[string]json2.Any](first.payload)!['name']!.str() == 'Temperature'
	client.remove_discovery(d)!
	second := receive_publish(captured)!
	assert second.retain
	assert second.qos == .at_least_once
	assert second.topic == first.topic
	assert second.payload == ''
	client.publish_state(d, '21.5')!
	third := receive_publish(captured)!
	assert third.topic == 'home/node-1/temperature/state'
	assert third.payload == '21.5'
	assert !third.retain
	client.disconnect()!
}

fn test_discovery_rejects_invalid_topic_segments() {
	for part in ['a/b', 'a+', '#', 'a\x00b'] {
		d := DiscoveryConfig{ object_id: part }
		d.payload() or {
			assert err.msg().contains('topic segment')
			continue
		}
		assert false
	}
}
