-- Pure-Lua per-monitor independent workspaces (replaces split-monitor-workspaces C++ plugin)

local M = {}

---@class SplitWorkspacesOpts
---@field monitors string[]        Ordered list of monitor names (e.g. { "DP-2", "DP-3" })
---@field count? integer           Workspaces per monitor (default: 10)
---@field mod? string              Modifier for switching workspaces (default: "SUPER")
---@field move_mod? string         Modifier for silent window moves (default: "SUPER + CTRL")
---@field start_workspace? integer Optional workspace ID to focus on startup

---@param opts SplitWorkspacesOpts
function M.setup(opts)
    local monitors = opts.monitors or {}
    local count = opts.count or 10
    local mod = opts.mod or "SUPER"
    local move_mod = opts.move_mod or "SUPER + CTRL"

    local monitor_offsets = {}

    for idx, mon_name in ipairs(monitors) do
        local offset = (idx - 1) * count
        monitor_offsets[mon_name] = offset

        for slot = 1, count do
            local ws_id = offset + slot
            local is_default = (opts.start_workspace and ws_id == opts.start_workspace)
                or (not (opts.start_workspace and idx == 1) and slot == 1)
            hl.workspace_rule({
                workspace = tostring(ws_id),
                monitor = mon_name,
                persistent = true,
                default = is_default,
            })
        end
    end

    local function resolve_workspace(slot)
        local mon = hl.get_active_monitor()
        if not mon then
            return slot
        end

        local offset = monitor_offsets[mon.name]
        if offset == nil then
            offset = (mon.id or 0) * count
        end
        return offset + slot
    end

    for slot = 1, count do
        local key = tostring(slot % 10) -- slot 10 maps to key "0"

        hl.bind(mod .. " + " .. key, function()
            hl.dispatch(hl.dsp.focus({ workspace = resolve_workspace(slot) }))
        end, { dont_inhibit = true }) -- work even when RustDesk etc. grab the keyboard

        hl.bind(move_mod .. " + " .. key, function()
            hl.dispatch(hl.dsp.window.move({
                workspace = resolve_workspace(slot),
                follow = false,
            }))
        end, { dont_inhibit = true })
    end

    if opts.start_workspace then
        hl.on("hyprland.start", function()
            hl.dispatch(hl.dsp.focus({ workspace = opts.start_workspace }))
        end)
    end
end

return M
