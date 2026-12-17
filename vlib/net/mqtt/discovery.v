module mqtt

import json2

// Component is a Home Assistant MQTT discovery component: the kind of entity
// described by a discovery payload.
pub enum Component {
	alarm_control_panel
	binary_sensor
	button
	camera
	climate
	cover
	device_tracker
	event
	fan
	humidifier
	image
	lawn_mower
	light
	lock
	notify
	number
	scene
	select
	sensor
	siren
	switch
	text
	update
	vacuum
	valve
	water_heater
}

// str returns the component name used in the discovery topic.
pub fn (c Component) str() string {
	return match c {
		.alarm_control_panel { 'alarm_control_panel' }
		.binary_sensor { 'binary_sensor' }
		.button { 'button' }
		.camera { 'camera' }
		.climate { 'climate' }
		.cover { 'cover' }
		.device_tracker { 'device_tracker' }
		.event { 'event' }
		.fan { 'fan' }
		.humidifier { 'humidifier' }
		.image { 'image' }
		.lawn_mower { 'lawn_mower' }
		.light { 'light' }
		.lock { 'lock' }
		.notify { 'notify' }
		.number { 'number' }
		.scene { 'scene' }
		.select { 'select' }
		.sensor { 'sensor' }
		.siren { 'siren' }
		.switch { 'switch' }
		.text { 'text' }
		.update { 'update' }
		.vacuum { 'vacuum' }
		.valve { 'valve' }
		.water_heater { 'water_heater' }
	}
}

// DeviceInfo describes the physical device an entity belongs to. Home
// Assistant groups the entities that share an identifier into one device.
pub struct DeviceInfo {
pub mut:
	identifiers    []string
	name           string
	manufacturer   string
	model          string
	sw_version     string
	hw_version     string
	via_device     string
	suggested_area string
}

// DiscoveryConfig describes one Home Assistant MQTT discovery entity. The
// zero value of a field is omitted from the payload, except payload_on and
// payload_off, which default to ON and OFF.
pub struct DiscoveryConfig {
pub mut:
	component             Component
	object_id             string
	node_id               string
	name                  string
	unique_id             string
	device_class          string
	unit_of_measurement   string
	icon                  string
	state_topic           string
	command_topic         string
	availability_topic    string
	json_attributes_topic string
	payload_on            string = 'ON'
	payload_off           string = 'OFF'
	state_class           string
	device                ?DeviceInfo
	// extra is merged into the payload last, so it can add keys or override
	// the ones above.
	extra map[string]string
}

// topic returns the discovery configuration topic,
// homeassistant/<component>/[<node_id>/]<object_id>/config.
pub fn (d DiscoveryConfig) topic() string {
	mut parts := ['homeassistant', d.component.str()]
	if d.node_id != '' {
		parts << d.node_id
	}
	parts << d.object_id
	parts << 'config'
	return parts.join('/')
}

// add_json_string adds key to fields unless value is empty.
fn add_json_string(mut fields map[string]json2.Any, key string, value string) {
	if value != '' {
		fields[key] = value
	}
}

fn (d DiscoveryConfig) validate_topic() ! {
	if d.object_id == '' {
		return error('mqtt: discovery object_id is required')
	}
	for part in [d.node_id, d.object_id] {
		if part.contains_any('/+#') || part.contains('\x00') {
			return error('mqtt: invalid discovery topic segment')
		}
	}
}

// payload returns the discovery configuration as JSON. Empty fields are
// omitted, the device block is encoded as dev, and extra entries are merged
// in.
pub fn (d DiscoveryConfig) payload() !string {
	d.validate_topic()!
	mut fields := map[string]json2.Any{}
	add_json_string(mut fields, 'name', d.name)
	add_json_string(mut fields, 'unique_id', d.unique_id)
	add_json_string(mut fields, 'device_class', d.device_class)
	add_json_string(mut fields, 'unit_of_measurement', d.unit_of_measurement)
	add_json_string(mut fields, 'icon', d.icon)
	add_json_string(mut fields, 'state_topic', d.state_topic)
	add_json_string(mut fields, 'command_topic', d.command_topic)
	add_json_string(mut fields, 'availability_topic', d.availability_topic)
	add_json_string(mut fields, 'json_attributes_topic', d.json_attributes_topic)
	add_json_string(mut fields, 'payload_on', d.payload_on)
	add_json_string(mut fields, 'payload_off', d.payload_off)
	add_json_string(mut fields, 'state_class', d.state_class)
	if dev := d.device {
		mut device := map[string]json2.Any{}
		if dev.identifiers.len > 0 {
			device['identifiers'] = dev.identifiers.map(json2.Any(it))
		}
		add_json_string(mut device, 'name', dev.name)
		add_json_string(mut device, 'manufacturer', dev.manufacturer)
		add_json_string(mut device, 'model', dev.model)
		add_json_string(mut device, 'sw_version', dev.sw_version)
		add_json_string(mut device, 'hw_version', dev.hw_version)
		add_json_string(mut device, 'via_device', dev.via_device)
		add_json_string(mut device, 'suggested_area', dev.suggested_area)
		fields['dev'] = device
	}
	for key, value in d.extra {
		fields[key] = value
	}
	return json2.encode(fields)
}

// publish_discovery publishes the discovery payload retained at QoS 1, so the
// broker keeps it and Home Assistant creates or updates the entity.
pub fn (mut c Client) publish_discovery(d DiscoveryConfig) ! {
	payload := d.payload()!
	c.publish_string(d.topic(), payload, .at_least_once, true)!
}

// remove_discovery publishes an empty retained payload to the discovery
// topic, which makes Home Assistant remove the entity.
pub fn (mut c Client) remove_discovery(d DiscoveryConfig) ! {
	d.validate_topic()!
	c.publish_string(d.topic(), '', .at_least_once, true)!
}

// publish_state publishes state to the entity's state topic.
pub fn (mut c Client) publish_state(d DiscoveryConfig, state string) ! {
	if d.state_topic == '' {
		return error('mqtt: discovery config has no state_topic')
	}
	c.publish_string(d.state_topic, state, .at_most_once, false)!
}

// publish_command publishes command to the entity's command topic.
pub fn (mut c Client) publish_command(d DiscoveryConfig, command string) ! {
	if d.command_topic == '' {
		return error('mqtt: discovery config has no command_topic')
	}
	c.publish_string(d.command_topic, command, .at_most_once, false)!
}
