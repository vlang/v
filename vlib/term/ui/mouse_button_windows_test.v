module ui

fn test_mouse_release_is_reported_without_movement() {
	mut ctx := Context{}
	for i, expected in [MouseButton.left, MouseButton.right, MouseButton.middle] {
		pressed, button := ctx.mouse_button_event(1 << i)
		assert pressed == .mouse_down
		assert button == expected
		released, previous := ctx.mouse_button_event(0)
		assert released == .mouse_up
		assert previous == expected
		assert ctx.mouse_down == .unknown
	}
}
