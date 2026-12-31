hl.config({
    general = {
      border_size = 2,
      gaps_out = 2,
      gaps_in = 2,
      col = {
        active_border = "#fc199a",
        inactive_border = "#9963ff",
      }
    },
    cursor = {
      no_hardware_cursors = true,
    },
    decoration = {
      active_opacity = 0.95,
      dim_inactive = true,
      dim_special = 0,
      dim_strength = 0.1,
      inactive_opacity = 0.9,
      rounding = 4,
      blur = {
        enabled = true,
        xray = true,
        special = false,
        new_optimizations = true,
        size = 14,
        passes = 4,
        brightness = 1,
        noise = 0.01,
        contrast = 1,
        popups = true,
        popups_ignorealpha = 0.6,
      },
      shadow = {
        enabled = false,
      },
    },
    misc = {
      disable_splash_rendering = true,
    },
})
