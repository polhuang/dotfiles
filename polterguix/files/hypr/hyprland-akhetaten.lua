-- Hyprland Lua configuration for akhetaten (deployed as ~/.config/hypr/hyprland.lua)

------------------
---- MONITORS ----
------------------

hl.monitor({
    output   = "",
    mode     = "highres",
    position = "auto",
    scale    = 2,
})

--------------------------------
---- WINDOWS AND WORKSPACES ----
--------------------------------

hl.workspace_rule({
    workspace = "s[true]",
    gaps_out  = { top = 140, right = 150, bottom = 140, left = 150 },
})

---------------------
---- KEYBINDINGS ----
---------------------

local mainMod = "SUPER"

for i = 1, 10 do
    local key = tostring(i % 10) -- 10 maps to key "0"
    hl.bind(mainMod .. " + " .. key,         hl.dsp.focus({ workspace = i }))
    hl.bind(mainMod .. " + SHIFT + " .. key, hl.dsp.focus({ workspace = i + 10 }))
end

-- laptop backlight brightness controls
hl.bind("XF86MonBrightnessUp",   hl.dsp.exec_cmd("brightnessctl set +10%"), { locked = true, repeating = true })
hl.bind("XF86MonBrightnessDown", hl.dsp.exec_cmd("brightnessctl set 10%-"), { locked = true, repeating = true })

----------------------------
---- BASE CONFIGURATION ----
----------------------------

require("base")
