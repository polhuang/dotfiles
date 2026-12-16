-- Native Lua actions replacing .bin/{toggle-gaps,toggle-magnify,focus-mode,terminal-view,move/return-browsers,startup}.sh

local M = {}

local gap_rules = {}
local focus_state = nil
local saved_terminals = nil
local saved_browsers = nil

--- Toggle outer gaps on the active workspace between wide (default_gap) and narrow (alt_gap).
---@param default_gap? HL.CssGap
---@param alt_gap? HL.CssGap
function M.toggle_gaps(default_gap, alt_gap)
    default_gap = default_gap or { top = 20, right = 800, bottom = 20, left = 800 }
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
            alt_rule = hl.workspace_rule({ workspace = key, gaps_out = alt_gap, enabled = false }),
            default_rule = hl.workspace_rule({ workspace = key, gaps_out = default_gap, enabled = false }),
        }
        gap_rules[key] = entry
    end

    entry.narrow = not entry.narrow
    entry.alt_rule:set_enabled(entry.narrow)
    entry.default_rule:set_enabled(not entry.narrow)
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
        if focus_state and focus_state.workspace then
            local target_win = focus_state.window or win
            pcall(hl.dispatch, hl.dsp.window.move({
                window = target_win,
                workspace = focus_state.workspace,
                follow = true,
            }))
            focus_state = nil
        end
    else
        focus_state = {
            window = win,
            workspace = win.workspace.name,
        }
        hl.dispatch(hl.dsp.window.move({
            window = win,
            workspace = "special:focus",
            follow = true,
        }))
    end
end

--- Gather all kitty windows (except special:admin) into special:terminals, or restore them.
function M.toggle_terminal_view()
    if saved_terminals ~= nil then
        for _, entry in ipairs(saved_terminals) do
            pcall(hl.dispatch, hl.dsp.window.move({
                window = entry.window,
                workspace = entry.workspace,
                follow = false,
            }))
        end
        saved_terminals = nil
        hl.dispatch(hl.dsp.workspace.toggle_special("terminals"))
        return
    end

    saved_terminals = {}
    for _, win in ipairs(hl.get_windows()) do
        local class = (win.class or ""):lower()
        local ws_name = win.workspace and win.workspace.name or nil
        if class:find("kitty", 1, true) and ws_name and ws_name ~= "special:admin" then
            table.insert(saved_terminals, { window = win, workspace = ws_name })
            hl.dispatch(hl.dsp.window.move({
                window = win,
                workspace = "special:terminals",
                follow = false,
            }))
        end
    end
    hl.dispatch(hl.dsp.workspace.toggle_special("terminals"))
end

--- Gather all Firefox windows (except special:admin) into special:browsers, or restore them.
function M.toggle_browsers()
    if saved_browsers ~= nil then
        for _, entry in ipairs(saved_browsers) do
            pcall(hl.dispatch, hl.dsp.window.move({
                window = entry.window,
                workspace = entry.workspace,
                follow = false,
            }))
        end
        saved_browsers = nil
        hl.dispatch(hl.dsp.workspace.toggle_special("browsers"))
        return
    end

    saved_browsers = {}
    for _, win in ipairs(hl.get_windows()) do
        local class = (win.class or ""):lower()
        local ws_name = win.workspace and win.workspace.name or nil
        if class:find("firefox", 1, true) and ws_name and ws_name ~= "special:admin" then
            table.insert(saved_browsers, { window = win, workspace = ws_name })
            hl.dispatch(hl.dsp.window.move({
                window = win,
                workspace = "special:browsers",
                follow = false,
            }))
        end
    end
    hl.dispatch(hl.dsp.workspace.toggle_special("browsers"))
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
