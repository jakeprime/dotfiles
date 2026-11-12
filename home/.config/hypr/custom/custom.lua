require("~/.config/hypr/custom/autostart.lua")
require("~/.config/hypr/custom/bindings.lua")
require("~/.config/hypr/custom/envs.lua")
require("~/.config/hypr/custom/input.lua")
require("~/.config/hypr/custom/monitors.lua")
require("~/.config/hypr/custom/rules.lua")
require("~/.config/hypr/custom/style.lua")

-- This is to stop text rendering so small on Steam. It's still blurry, so not great, but at least
-- readable. I don't know what other effect this will have though.
hl.config({
	xwayland = {
		--    force_zero_scaling = false,
	},
})
