-- Native Lua actions replacing .bin/{toggle-gaps,toggle-magnify,focus-mode,terminal-view,move/return-browsers,startup}.sh

local M = {}

local gap_rules = {}
local focus_origins = {}
local saved_views = {}

-- Clean up saved focus origin when a window closes
hl.on("window.close", function(win)
    if win and win.address then
        focus_origins[win.address] = nil
    end
end)

--- Toggle narrow outer gaps (20px) on the active workspace; disabling restores the workspace's natural rule.
---@param alt_gap? HL.CssGap
function M.toggle_gaps(alt_gap)
    alt_gap = alt_gap or { top = 20, right = 20, bottom = 20, left = 20 }

    local ws = hl.get_active_workspace()
    if not ws then
        return
    end

    local key = ws.name ~= "" and ws.name or tostring(ws.id)
    local entry = gap_rules[key]

    if not entry then
        entry = {
            narrow = false,
            rule = hl.workspace_rule({ workspace = key, gaps_out = alt_gap, enabled = false }),
        }
        gap_rules[key] = entry
    end

    entry.narrow = not entry.narrow
    entry.rule:set_enabled(entry.narrow)
end

--- Toggle floating magnification (75% of active monitor, centered) on the active window.
function M.toggle_magnify()
    local win = hl.get_active_window()
    if not win then
        return
    end

    if win.floating then
        hl.dispatch(hl.dsp.window.float({ action = "toggle" }))
        return
    end

    hl.dispatch(hl.dsp.window.float({ action = "toggle" }))

    local mon = hl.get_active_monitor()
    if mon then
        local scale = (mon.scale and mon.scale > 0) and mon.scale or 1
        local w = mon.width / scale
        local h = mon.height / scale
        if mon.transform == 1 or mon.transform == 3 or mon.transform == 5 or mon.transform == 7 then
            w, h = h, w
        end
        hl.dispatch(hl.dsp.window.resize({
            x = math.floor(w * 0.75),
            y = math.floor(h * 0.75),
            relative = false,
        }))
    end

    hl.dispatch(hl.dsp.window.center())
end

--- Move the active window into special:focus, or restore it back to its original workspace.
function M.focus_mode()
    local win = hl.get_active_window()
    if not win or not win.workspace then
        return
    end

    if win.workspace.name == "special:focus" then
        local origin = win.address and focus_origins[win.address] or nil
        if win.address then
            focus_origins[win.address] = nil
        end

        if not origin then
            local mon = hl.get_active_monitor()
            origin = (mon and mon.active_workspace and mon.active_workspace.name ~= "")
                and mon.active_workspace.name
                or "1"
        end

        pcall(hl.dispatch, hl.dsp.window.move({
            window = win,
            workspace = origin,
            follow = true,
        }))
    else
        if win.address then
            focus_origins[win.address] = win.workspace.name
        end
        hl.dispatch(hl.dsp.window.move({
            window = win,
            workspace = "special:focus",
            follow = true,
        }))
    end
end

--- Shared helper to gather/restore all windows matching a class substring into a special workspace.
---@param key string
---@param class_substr string
---@param special_name string
local function toggle_class_view(key, class_substr, special_name)
    local target_ws = "special:" .. special_name
    local saved = saved_views[key]

    if saved ~= nil then
        for _, entry in ipairs(saved) do
            pcall(hl.dispatch, hl.dsp.window.move({
                window = entry.window,
                workspace = entry.workspace,
                follow = false,
            }))
        end
        saved_views[key] = nil
        hl.dispatch(hl.dsp.workspace.toggle_special(special_name))
        return
    end

    local gathered = {}
    for _, win in ipairs(hl.get_windows()) do
        local class = (win.class or ""):lower()
        local ws_name = win.workspace and win.workspace.name or nil
        if class:find(class_substr, 1, true)
            and ws_name
            and ws_name ~= "special:admin"
            and ws_name ~= target_ws
        then
            table.insert(gathered, { window = win, workspace = ws_name })
            hl.dispatch(hl.dsp.window.move({
                window = win,
                workspace = target_ws,
                follow = false,
            }))
        end
    end

    if #gathered == 0 then
        return
    end

    saved_views[key] = gathered
    hl.dispatch(hl.dsp.workspace.toggle_special(special_name))
end

--- Gather all kitty windows (except special:admin) into special:terminals, or restore them.
function M.toggle_terminal_view()
    toggle_class_view("terminals", "kitty", "terminals")
end

--- Gather all Firefox windows (except special:admin) into special:browsers, or restore them.
function M.toggle_browsers()
    toggle_class_view("browsers", "firefox", "browsers")
end

--- Run delayed startup apps (replaces ~/.bin/startup.sh).
---@param editor_cmd string
function M.run_startup(editor_cmd)
    hl.exec_cmd("discord")
    hl.timer(function()
        hl.exec_cmd(editor_cmd, { workspace = "special:emacs" })
    end, { timeout = 5000, type = "oneshot" })
end

return M
