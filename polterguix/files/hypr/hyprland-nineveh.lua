-- Hyprland Lua configuration for nineveh (deployed as ~/.config/hypr/hyprland.lua)

------------------
---- MONITORS ----
------------------

hl.monitor({
    output   = "DP-2", -- gigabyte
    mode     = "3840x2160@144",
    position = "0x0",
    scale    = 1,
})

hl.monitor({
    output   = "DP-3", -- left-most dell
    mode     = "3840x2160@60",
    position = "-3840x0",
    scale    = 1,
})

-------------------------------
---- ENVIRONMENT VARIABLES ----
-------------------------------

-- nvidia
hl.env("LIBVA_DRIVER_NAME", "nvidia")
hl.env("GBM_BACKEND", "nvidia-drm")
hl.env("__GLX_VENDOR_LIBRARY_NAME", "nvidia")
hl.env("NVD_BACKEND", "direct")

-- cursor
hl.env("XCURSOR_SIZE", "24")
hl.env("HYPRCURSOR_SIZE", "24")

-----------------------
---- HOST SETTINGS ----
-----------------------

hl.config({
    cursor = {
        no_hardware_cursors = false, -- flip back to true if cursor flicker appears on Nvidia
    },
    misc = {
        vrr = 2, -- fullscreen VRR (Gigabyte M28U is VRR-capable)
    },
    render = {
        direct_scanout        = 2, -- auto direct scanout for games
        new_render_scheduling = true,
    },
    opengl = {
        nvidia_anti_flicker = false,
    },
})

----------------------------------
---- PER-MONITOR WORKSPACES ------
----------------------------------

local split_workspaces = require("split_workspaces")
split_workspaces.setup({
    monitors        = { "DP-2", "DP-3" },
    count           = 10,
    mod             = "SUPER",
    move_mod        = "SUPER + CTRL",
    start_workspace = 5,
})

--------------------------------
---- WINDOWS AND WORKSPACES ----
--------------------------------

hl.workspace_rule({
    workspace = "w[t1]",
    gaps_out  = { top = 20, right = 800, bottom = 20, left = 800 },
})

local wide_specials = {
    "special:admin",
    "special:utils",
    "special:chat",
    "special:emacs",
    "special:focus",
    "special:keys",
    "special:music",
    "special:mail",
}

for _, ws in ipairs(wide_specials) do
    hl.workspace_rule({
        workspace = ws,
        gaps_out  = { top = 200, right = 900, bottom = 200, left = 900 },
    })
end

hl.workspace_rule({
    workspace = "special:agenda",
    gaps_out  = { top = 200, right = 500, bottom = 200, left = 500 },
})

hl.workspace_rule({
    workspace = "special:capture",
    gaps_out  = { top = 600, right = 1400, bottom = 600, left = 1400 },
})

hl.window_rule({
    name  = "lefty-geometry",
    match = { workspace = "special:lefty" },
    size  = "20% 96%",
    move  = "15 65",
})

-----------------------------
---- BRIGHTNESS CONTROLS ----
-----------------------------

hl.bind("XF86MonBrightnessUp",   hl.dsp.exec_cmd("ddcutil setvcp 10 + 10"), { locked = true, repeating = true })
hl.bind("XF86MonBrightnessDown", hl.dsp.exec_cmd("ddcutil setvcp 10 - 10"), { locked = true, repeating = true })

----------------------------
---- BASE CONFIGURATION ----
----------------------------

require("base")
