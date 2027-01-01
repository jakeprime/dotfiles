-- Application bindings
hl.bind("SUPER + comma", hl.dsp.exec_cmd("makoctl dismiss"), { description = "Dismiss last notification" })

-- custom binds
hl.bind("SUPER + R", hl.dsp.exec_cmd("hyprland-run"))
hl.bind("ALT + space", hl.dsp.exec_cmd("wlr-which-key"), { description = "Whichkey" })
hl.bind("SUPER + P", hl.dsp.exec_cmd("grim -g \"$(slurp)\" - | wl-copy"), { description = "Capture region to clipboard" })
hl.bind("SUPER + Q", hl.dsp.window.close(), { description = "Close active window" })
hl.bind("SUPER + return", hl.dsp.exec_cmd("uwsm-app -- xdg-terminal-exec"), { description = "Terminal" })
hl.bind("SUPER + space", hl.dsp.exec_cmd("vicinae toggle"), { description = "Vicinae" })
hl.bind("SUPER + ALT + C", hl.dsp.exec_cmd("vicinae vicinae://launch/clipboard/history"), { description = "Clipboard" })
hl.bind("SUPER + CTRL + Q", hl.dsp.exec_cmd("loginctl lock-session"), { description = "Lock screen" })
hl.bind("SUPER + SHIFT + C", hl.dsp.exec_cmd("omarchy-launch-browser --profile-directory=\"Profile 2\""), { description = "Browser - Cleo" })
hl.bind("SUPER + SHIFT + B", hl.dsp.exec_cmd("uwsm-app \"$(xdg-settings get default-web-browser)\""), { description = "Browser" })
hl.bind("SUPER + SHIFT + E", hl.dsp.exec_cmd("omarchy-launch-or-focus emacs \"uwsm app -- emacs\""), { description = "Emacs" })
hl.bind("SUPER + SHIFT + P", hl.dsp.exec_cmd("grim -g \"$(slurp)\" - | tesseract stdin stdout -l eng | wl-copy"), { description = "OCR" })

hl.bind("SUPER + ALT + T", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/tile-all-windows.sh"), { description = "Tile all" })
hl.bind("SUPER + ALT + V", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/float-all-windows.sh"), { description = "Float all" })

hl.bind("SUPER + SHIFT + A", hl.dsp.exec_cmd("omarchy-launch-webapp \"https://chatgpt.com\" --profile-directory=\"Profile 2\""), { description = "ChatGPT" })
hl.bind("SUPER + SHIFT + S", hl.dsp.exec_cmd("omarchy-launch-webapp \"https://app.slack.com/client/T0D8K6092\" --profile-directory=\"Profile 2\""), { description = "Slack" })
hl.bind("SUPER + SHIFT + W", hl.dsp.exec_cmd("jake-launch-webapp \"WhatsApp Web\""), { description = "WhatsApp" })

-- set class names for tuis
hl.bind("SUPER + SHIFT + D", hl.dsp.exec_cmd("$TERMINAL --class=docker -e lazydocker"), { description = "Docker" })

-- window snapping
hl.bind("ALT + CTRL + D", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"left-third\""))
hl.bind("ALT + CTRL + F", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"center-third\""))
hl.bind("ALT + CTRL + G", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"right-third\""))

hl.bind("ALT + CTRL + H", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"left-half\""))
hl.bind("ALT + CTRL + left", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"left-half\""))
hl.bind("ALT + CTRL + L", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"right-half\""))
hl.bind("ALT + CTRL + right", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"right-half\""))

hl.bind("ALT + CTRL + E", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"left-twothirds\""))
hl.bind("ALT + CTRL + T", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"right-twothirds\""))

hl.bind("ALT + CTRL + return", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"fullscreen\""))

hl.bind("ALT + CTRL + K", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"up\""))
hl.bind("ALT + CTRL + J", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/snap_window.sh \"down\""))

-- hyprswitch application switcher
hl.bind("SUPER + tab", hl.dsp.exec_cmd("hyprswitch gui --do-initial-execute --sort-recent"))
hl.bind("SUPER + tab", hl.dsp.submap("switch"))
-- release
hl.bind("SUPER + SUPER_L", hl.dsp.exec_cmd("hyprswitch close"), { release = true, transparent = true })
hl.bind("SUPER + SUPER_L", hl.dsp.submap("reset"), { release = true, transparent = true })
hl.bind("SUPER + SUPER_R", hl.dsp.exec_cmd("hyprswitch close"), { release = true, transparent = true })
hl.bind("SUPER + SUPER_R", hl.dsp.submap("reset"), { release = true, transparent = true })

hl.define_submap("switch", function()
    -- allow repeated window switching in submap (same keys as repeating while starting)
    hl.bind("SUPER + tab", hl.dsp.exec_cmd("hyprswitch gui -m --sort-recent"))
    hl.bind("SUPER + right", hl.dsp.exec_cmd("hyprswitch gui -m --sort-recent"))
    hl.bind("SUPER + SHIFT + tab", hl.dsp.exec_cmd("hyprswitch gui -r --sort-recent"))
    hl.bind("SUPER + left", hl.dsp.exec_cmd("hyprswitch gui -r --sort-recent"))

    -- close without going to window
    hl.bind("escape", hl.dsp.exec_cmd("hyprswitch close --kill"))
    hl.bind("escape", hl.dsp.submap("reset"))
end)

hl.bind("SUPER + grave", hl.dsp.exec_cmd("hyprswitch simple -s"))
hl.bind("SUPER + SHIFT + grave", hl.dsp.exec_cmd("hyprswitch simple -s -r"))

hl.bind("SUPER + ALT + CTRL + H", hl.dsp.window.move({ monitor = "l" }))
hl.bind("SUPER + ALT + CTRL + left", hl.dsp.window.move({ monitor = "l" }))
hl.bind("SUPER + ALT + CTRL + L", hl.dsp.window.move({ monitor = "r" }))
hl.bind("SUPER + ALT + CTRL + right", hl.dsp.window.move({ monitor = "r" }))

hl.bind("SUPER + ALT + L", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/switch-keyboard-profile.sh \"laptop\""), { description = "Set keyboard to Laptop" })
hl.bind("SUPER + ALT + M", hl.dsp.exec_cmd("~/.config/hypr/custom/scripts/switch-keyboard-profile.sh \"split\""), { description = "Set keyboard to Split" })

-- media
-- Volume, brightness, keyboard backlight, and touchpad controls.
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("jake-audio 5%+"), { description = "Volume up", locked = true, repeating = true })
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("jake-audio 5%-"), { description = "Volume down", locked = true, repeating = true })
hl.bind("SHIFT + ALT + XF86AudioRaiseVolume", hl.dsp.exec_cmd("jake-audio 1%+"), { description = "Volume up fine", locked = true, repeating = true })
hl.bind("SHIFT + ALT + XF86AudioLowerVolume", hl.dsp.exec_cmd("jake-audio 1%-"), { description = "Volume down fine", locked = true, repeating = true })
hl.bind("XF86AudioMute", hl.dsp.exec_cmd("jake-audio mute"), { description = "Toggle mute", locked = true })
hl.bind("XF86MonBrightnessUp", hl.dsp.exec_cmd("jake-brightness up"), { description = "Brightness up", locked = true, repeating = true })
hl.bind("XF86MonBrightnessDown", hl.dsp.exec_cmd("jake-brightness down"), { description = "Brightness down", locked = true, repeating = true })

-- Media controls.
hl.bind("XF86AudioNext", hl.dsp.exec_cmd("playerctl next"), { description = "Next track", locked = true })
hl.bind("XF86AudioPause", hl.dsp.exec_cmd("playerctl play-pause"), { description = "Pause", locked = true })
hl.bind("XF86AudioPlay", hl.dsp.exec_cmd("playerctl play-pause"), { description = "Play", locked = true })
hl.bind("XF86AudioPrev", hl.dsp.exec_cmd("playerctl previous"), { description = "Previous track", locked = true })
