paneru.setup({
    options = {
	focus_follows_mouse = false,
	mouse_follows_focus = false,
	preset_column_widths = { 0.25, 0.4, 0.6, 0.75, 1 },
	sliver_width = 1
    },
    padding = { left = 10, right = 10 },
    swipe = { gesture = {
	fingers_count = 3,
	overview_fingers = 4
    } },
    bindings = {
	-- In-Workspace Focus (Emacs style)
	["window focus west"]  = "cmd + ctrl + alt - b",
	["window focus east"]  = "cmd + ctrl + alt - f",

	-- Window Swapping (Emacs style)
	["window swap west"]  = "cmd + ctrl + alt + shift - b",
	["window swap east"]  = "cmd + ctrl + alt + shift - f",

	-- Virtual Workspaces Focus (Arrow Keys)
	["window virtualnum 1"] = "cmd + ctrl + alt - 1",
	["window virtualnum 2"] = "cmd + ctrl + alt - 2",
	["window virtualnum 3"] = "cmd + ctrl + alt - 3",

	-- Virtual Workspace Movement (Arrow Keys)
	["window virtualmovenum 1"]  = "cmd + ctrl + alt + shift - 1",
	["window virtualmovenum 2"]  = "cmd + ctrl + alt + shift - 2",
	["window virtualmovenum 3"]  = "cmd + ctrl + alt + shift - 3",

	-- Stacking & Layout Controls
	["window stack"]    = "cmd + ctrl + alt - x",
	["window unstack"]  = "cmd + ctrl + alt - c",

	-- Resizing & Positioning
	["window resize"]            = "cmd + ctrl + alt - r",
	["window shrink"]            = "cmd + ctrl + alt - s",
	["window center"]            = "cmd + ctrl + alt - c",
	["window manage"]            = "cmd + ctrl + alt - m",
	["overview"]                 = "cmd + ctrl + alt - v",
    },
    decorations = { inactive = { dim = { opacity = -0.1, opacity_night = -0.1 } } },
    restore = { enabled = true, startup_grace_ms = 2000 },
    windows = {
	all = { title = ".*", vertical_padding = 20, horizontal_padding = 10 },
	colors = { title = "^Colors$", floating = true },
	fonts = { title = "^Fonts$", floating = true },
	fonts = { title = "ytr", floating = true },
	messages = { title = ".*", bundle_id = "com.apple.MobileSMS", floating = true },
	facetime = { title = ".*", bundle_id = "com.apple.Facetime", floating = true },
	devicehub = { title = ".*", bundle_id = "com.apple.dt.Devices", floating = true },
	iina = { title = ".*", bundle_id = "com.colliderli.iina", floating = true },
    },
})
