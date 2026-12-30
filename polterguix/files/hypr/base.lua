-- Shared Hyprland Lua base configuration (loaded by host configs via require("base"))

local actions = require("actions")

local M = {}

local mainMod = "SUPER"
M.mainMod = mainMod

-------------------------------
---- ENVIRONMENT VARIABLES ----
-------------------------------

-- display
hl.env("GDK_SCALE", "1")
hl.env("GDK_BACKEND", "wayland,x11,*")

-- toolkits
hl.env("XDG_CURRENT_DESKTOP", "Hyprland")
hl.env("XDG_SESSION_TYPE", "wayland")
hl.env("XDG_SESSION_DESKTOP", "Hyprland")
hl.env("QT_AUTO_SCREEN_SCALE_FACTOR", "1")
hl.env("QT_QPA_PLATFORM", "wayland;xcb")
hl.env("QT_WAYLAND_DISABLE_WINDOWDECORATION", "1")
hl.env("CLUTTER_BACKEND", "wayland")
hl.env("ELM_ENGINE", "wayland")
hl.env("ECORE_EVAS_ENGINE", "wayland")
hl.env("RTC_USE_PIPEWIRE", "true")
hl.env("SDL_VIDEODRIVER", "wayland")

-- applications
hl.env("ELECTRON_OZONE_PLATFORM_HINT", "auto")
hl.env("KITTY_ENABLE_WAYLAND", "1")
hl.env("MOZ_ENABLE_WAYLAND", "1")

-- input
hl.env("GTK_IM_MODULE", "fcitx")
hl.env("QT_IM_MODULE", "fcitx")
hl.env("XMODIFIERS", "@im=fcitx")
hl.env("SDL_IM_MODULE", "fcitx")

-- cursor
hl.env("XCURSOR_SIZE", "24")

------------------
---- PROGRAMS ----
------------------

local prog = {
    terminal            = "kitty",
    alt_terminal        = "ghostty",
    btop                = 'kitty "btop"',
    file_manager        = "nautilus --new-window",
    menu                = "~/.config/rofi/scripts/launcher_t1",
    editor              = "emacsclient -c -a=''",
    browser             = "firefox --enable-features=UseOzonePlatform --ozone-platform=wayland --enable-wayland-ime",
    agenda              = [[emacsclient -c -a='' -e '(progn (org-agenda nil "d") (delete-other-windows))' & ticktick]],
    capture             = [[emacsclient -c -a='' -e '(progn (org-roam-dailies-capture-today) (delete-other-windows) (setq my/delete-frame-after-capture 1))']],
    pbrowser            = "librewolf",
    dictionary          = "~/.config/rofi/scripts/rofi_dictionary.sh",
    postoffice          = "swaync-client -t -sw",
    clear_notifications = "swaync-client -C",
    openclaw            = [[ghostty -e zsh -c 'eval "$(keychain --eval --quiet id_ed25519)" && ssh -t akhetaten "source ~/.nvm/nvm.sh && openclaw tui"']],
    password            = "1password",
    mail                = "emacsclient -c -a='' -e '(mu4e)'",
}
M.prog = prog

-------------------
---- AUTOSTART ----
-------------------

hl.on("hyprland.start", function()
    hl.exec_cmd("/usr/lib/polkit-kde-authentication-agent-1")
    hl.exec_cmd("dbus-update-activation-environment --systemd WAYLAND_DISPLAY DISPLAY XDG_CURRENT_DESKTOP XDG_RUNTIME_DIR DBUS_SESSION_BUS_ADDRESS")
    hl.exec_cmd("systemctl --user import-environment WAYLAND_DISPLAY DISPLAY XDG_RUNTIME_DIR DBUS_SESSION_BUS_ADDRESS")
    hl.exec_cmd("systemctl --user start sunshine")
    hl.exec_cmd("waybar")
    hl.exec_cmd("hyprpaper")
    hl.exec_cmd("swaync")
    hl.exec_cmd("hypridle")
    hl.exec_cmd("hyprshade auto")
    hl.exec_cmd("udiskie")
    hl.exec_cmd("nm-applet")
    hl.exec_cmd("slack")
    hl.exec_cmd("fcitx5 -d")
    hl.exec_cmd("wl-paste --type text --watch cliphist store")
    hl.exec_cmd("wl-paste --type image --watch cliphist store")

    hl.exec_cmd("keymapp",                      { workspace = "special:keys silent" })
    hl.exec_cmd(prog.btop,                      { workspace = "special:admin silent" })
    hl.exec_cmd("protonmail-bridge",            { workspace = "special:utils silent" })
    hl.exec_cmd("obs --disable-shutdown-check", { workspace = "special:utils silent" })
    hl.exec_cmd("1password",                    { workspace = "special:utils silent" })
    hl.exec_cmd("spotify-launcher",             { workspace = "special:music silent" })
    hl.exec_cmd("wasistlos",                    { workspace = "special:chat silent" })

    actions.run_startup(prog.editor)
end)

-----------------------
---- LOOK AND FEEL ----
-----------------------

hl.config({
    general = {
        gaps_in     = 10,
        gaps_out    = 20,
        border_size = 2,

        col = {
            active_border   = { colors = { "rgba(33ccffee)", "rgba(00ff99ee)" }, angle = 45 },
            inactive_border = "rgba(595959aa)",
        },

        resize_on_border = false,
        allow_tearing    = false,
        layout           = "dwindle",

        snap = {
            enabled = true,
        },
    },

    decoration = {
        rounding           = 10,
        active_opacity     = 1.0,
        inactive_opacity   = 0.8,
        fullscreen_opacity = 1.0,

        blur = {
            enabled        = true,
            size           = 4,
            passes         = 2,
            ignore_opacity = false,
            xray           = true,
        },

        shadow = {
            enabled      = true,
            range        = 3,
            render_power = 3,
            color        = 0x66000000,
        },
    },

    animations = {
        enabled = true,
    },

    dwindle = {
        preserve_split = true,
    },

    misc = {
        force_default_wallpaper  = 0,
        disable_hyprland_logo    = true,
        disable_splash_rendering = true,
        close_special_on_empty   = true,
        focus_on_activate        = true,
    },

    cursor = {
        inactive_timeout = 5,
    },

    input = {
        follow_mouse         = 1,
        resolve_binds_by_sym = true,
        sensitivity          = 0,
        repeat_rate          = 40,
        repeat_delay         = 250,

        touchpad = {
            natural_scroll = true,
        },
    },
})

--------------------
---- ANIMATIONS ----
--------------------

hl.curve("easeOutQuint", { type = "bezier", points = { { 0.23, 1 }, { 0.32, 1 } } })
hl.curve("quick",        { type = "bezier", points = { { 0.15, 0 }, { 0.1, 1 }  } })
hl.curve("overshot",     { type = "bezier", points = { { 0.7, 0.6 }, { 0.1, 1.1 } } })
hl.curve("snappy",       { type = "spring", mass = 1, stiffness = 320, dampening = 26 })

hl.animation({ leaf = "windows",          enabled = true, speed = 5,   spring = "snappy",       style = "popin 85%" })
hl.animation({ leaf = "windowsIn",        enabled = true, speed = 5,   spring = "snappy",       style = "popin 85%" })
hl.animation({ leaf = "windowsOut",       enabled = true, speed = 4,   bezier = "quick",        style = "popin 85%" })
hl.animation({ leaf = "windowsMove",      enabled = true, speed = 5,   spring = "snappy" })
hl.animation({ leaf = "border",           enabled = true, speed = 10,  bezier = "easeOutQuint" })
hl.animation({ leaf = "fade",             enabled = true, speed = 4,   bezier = "easeOutQuint" })
hl.animation({ leaf = "layers",           enabled = true, speed = 3,   bezier = "easeOutQuint" })
hl.animation({ leaf = "layersIn",         enabled = true, speed = 3,   bezier = "easeOutQuint", style = "fade" })
hl.animation({ leaf = "layersOut",        enabled = true, speed = 2.5, bezier = "quick",        style = "fade" })
hl.animation({ leaf = "workspaces",       enabled = true, speed = 6,   bezier = "overshot",     style = "slide" })
hl.animation({ leaf = "specialWorkspace", enabled = true, speed = 6,   bezier = "overshot",     style = "slide" })

---------------------
---- KEYBINDINGS ----
---------------------

hl.bind(mainMod .. " + SHIFT + C", hl.dsp.window.close())
hl.bind(mainMod .. " + SHIFT + Q", hl.dsp.exec_cmd("command -v hyprshutdown >/dev/null 2>&1 && hyprshutdown || hyprctl dispatch 'hl.dsp.exit()'"))
hl.bind(mainMod .. " + T",         hl.dsp.layout("togglesplit"))
hl.bind(mainMod .. " + W",         hl.dsp.exec_cmd("pkill rofi || " .. prog.menu))
hl.bind(mainMod .. " + M",         function() actions.toggle_gaps() end)

-- programs
hl.bind(mainMod .. " + SPACE",              hl.dsp.exec_cmd(prog.terminal))
hl.bind(mainMod .. " + E",                  hl.dsp.exec_cmd(prog.editor))
hl.bind(mainMod .. " + Q",                  hl.dsp.exec_cmd(prog.browser))
hl.bind(mainMod .. " + P",                  hl.dsp.exec_cmd(prog.pbrowser))
hl.bind("CTRL + ALT + SHIFT + F",           hl.dsp.exec_cmd(prog.file_manager))
hl.bind(mainMod .. " + CTRL + ALT + SHIFT + 1", hl.dsp.exec_cmd(prog.password .. " --quick-access"))
hl.bind(mainMod .. " + A",                  hl.dsp.exec_cmd(prog.agenda))
hl.bind(mainMod .. " + V",                  hl.dsp.workspace.toggle_special("openclaw"))

-- utilities
hl.bind(mainMod .. " + C",     hl.dsp.exec_cmd("pkill rofi || cliphist list | rofi -dmenu | cliphist decode | wl-copy"), { release = true })
hl.bind(mainMod .. " + D",     hl.dsp.exec_cmd("pkill rofi || " .. prog.dictionary), { release = true })
hl.bind(mainMod .. " + EQUAL",         hl.dsp.exec_cmd(prog.postoffice))
hl.bind(mainMod .. " + SHIFT + EQUAL", hl.dsp.exec_cmd(prog.clear_notifications))

-- modify window
hl.bind(mainMod .. " + CTRL + F", hl.dsp.window.float({ action = "toggle" }))
hl.bind(mainMod .. " + CTRL + M", hl.dsp.window.fullscreen({ mode = "fullscreen", action = "toggle" }), { dont_inhibit = true })
hl.bind(mainMod .. " + CTRL + D", hl.dsp.window.pseudo())

-- focus current window (big)
hl.bind(mainMod .. " + B", actions.toggle_magnify)

-- move focus with mainMod + hjkl
hl.bind(mainMod .. " + H", hl.dsp.focus({ direction = "left" }))
hl.bind(mainMod .. " + L", hl.dsp.focus({ direction = "right" }))
hl.bind(mainMod .. " + K", hl.dsp.focus({ direction = "up" }))
hl.bind(mainMod .. " + J", hl.dsp.focus({ direction = "down" }))

-- swap window with mainMod + CTRL + hjkl
hl.bind(mainMod .. " + CTRL + H", hl.dsp.window.swap({ direction = "l" }))
hl.bind(mainMod .. " + CTRL + L", hl.dsp.window.swap({ direction = "r" }))
hl.bind(mainMod .. " + CTRL + K", hl.dsp.window.swap({ direction = "u" }))
hl.bind(mainMod .. " + CTRL + J", hl.dsp.window.swap({ direction = "d" }))

-- resize active window using arrow keys
hl.bind(mainMod .. " + right", hl.dsp.window.resize({ x = 20,  y = 0,   relative = true }), { repeating = true })
hl.bind(mainMod .. " + left",  hl.dsp.window.resize({ x = -20, y = 0,   relative = true }), { repeating = true })
hl.bind(mainMod .. " + up",    hl.dsp.window.resize({ x = 0,   y = -20, relative = true }), { repeating = true })
hl.bind(mainMod .. " + down",  hl.dsp.window.resize({ x = 0,   y = 20,  relative = true }), { repeating = true })

-- cycle focus / previous window / previous workspace
hl.bind(mainMod .. " + O",      hl.dsp.window.cycle_next())
hl.bind(mainMod .. " + TAB",    hl.dsp.focus({ last = true }))
hl.bind(mainMod .. " + ESCAPE", hl.dsp.focus({ workspace = "previous" }), { dont_inhibit = true })

-- focus mode & window type views
hl.bind(mainMod .. " + F",        actions.focus_mode)
hl.bind(mainMod .. " + Z",        actions.toggle_terminal_view)
hl.bind(mainMod .. " + CTRL + B", actions.toggle_browsers)

-- special workspaces
hl.bind(mainMod .. " + S",        hl.dsp.workspace.toggle_special("emacs"))
hl.bind(mainMod .. " + CTRL + S", hl.dsp.workspace.toggle_special("lefty"))
hl.bind(mainMod .. " + X",        hl.dsp.workspace.toggle_special("capture"))

local hyper = mainMod .. " + CTRL + ALT + SHIFT"
local special_binds = {
    -- right hand
    { "M",      "admin" },    -- 1
    { "COMMA",  "utils" },    -- 2
    { "PERIOD", "keys" },     -- 3
    { "J",      "music" },    -- 4
    { "K",      "emacs" },    -- 5
    { "L",      "chat" },     -- 6
    { "U",      "agenda" },   -- 7
    { "I",      "mail" },     -- 8
    { "O",      "aquarium" }, -- 9
    -- left hand
    { "X",      "admin" },    -- 1
    { "C",      "utils" },    -- 2
    { "V",      "keys" },     -- 3
    { "S",      "music" },    -- 4
    { "F",      "chat" },     -- 6
    { "W",      "agenda" },   -- 7
    { "E",      "mail" },     -- 8
    { "R",      "aquarium" }, -- 9
}

for _, b in ipairs(special_binds) do
    hl.bind(hyper .. " + " .. b[1], hl.dsp.workspace.toggle_special(b[2]))
end

-- groups
hl.bind(mainMod .. " + G", hl.dsp.group.toggle())
hl.bind(hyper .. " + TAB", hl.dsp.group.next(), { release = true })

-- scroll through existing workspaces with mainMod + scroll
hl.bind(mainMod .. " + mouse_down", hl.dsp.focus({ workspace = "e+1" }))
hl.bind(mainMod .. " + mouse_up",   hl.dsp.focus({ workspace = "e-1" }))

-- move/resize windows with mainMod + LMB/RMB and dragging
hl.bind(mainMod .. " + mouse:272", hl.dsp.window.drag(),   { mouse = true })
hl.bind(mainMod .. " + mouse:273", hl.dsp.window.resize(), { mouse = true })

-- volume controls
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("wpctl set-volume -l 1.5 @DEFAULT_AUDIO_SINK@ 5%+"), { locked = true, repeating = true })
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-"),        { locked = true, repeating = true })
hl.bind("XF86AudioMute",        hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"),       { locked = true })

-- shaders
hl.bind("CTRL + ALT + SHIFT + S", hl.dsp.exec_cmd([[hyprshade on "$(find $HOME/.dotfiles/.config/hypr/shaders/ | sed -n '2,$p' | rofi -dmenu)"]]))

-- global app-specific keybinds
hl.bind("CTRL + ALT + SHIFT + 2", hl.dsp.exec_cmd([[grim -g "$(slurp)" - | swappy -f -]]))
hl.bind("CTRL + ALT + SHIFT + 1", hl.dsp.exec_cmd(prog.password .. " --quick-access"))

-- firefox / youtube & obs shortcuts
local yt_window = [[title:^(.*(YouTube|\[DEMO\]).*)$]]
hl.bind("CTRL + SHIFT + ALT + SPACE", hl.dsp.send_shortcut({ mods = "SHIFT", key = "SPACE", window = yt_window }))
hl.bind("CTRL + SHIFT + ALT + left",  hl.dsp.send_shortcut({ mods = "SHIFT", key = "left",  window = yt_window }))
hl.bind("CTRL + SHIFT + ALT + right", hl.dsp.send_shortcut({ mods = "SHIFT", key = "right", window = yt_window }))

hl.bind("CTRL + ALT + SHIFT + O", hl.dsp.send_shortcut({ mods = "ALT", key = "F9", window = [[class:^(com\.obsproject\.Studio)$]] }))

--------------------------------
---- WINDOWS AND WORKSPACES ----
--------------------------------

hl.window_rule({
    name      = "btop-to-admin",
    match     = { class = "^kitty$", title = "^btop$" },
    workspace = "special:admin",
})

hl.window_rule({
    name  = "nautilus-float",
    match = { class = "org.gnome.Nautilus" },
    float = true,
    size  = "50% 50%",
})

hl.window_rule({
    name      = "proton-bridge-to-utils",
    match     = { class = "proton-bridge" },
    workspace = "special:utils",
})

for _, chat_class in ipairs({ "discord", "wasistlos", "Slack" }) do
    hl.window_rule({
        name      = chat_class:lower() .. "-to-chat",
        match     = { class = chat_class },
        workspace = "special:chat",
    })
end

hl.window_rule({
    name      = "ticktick-to-agenda",
    match     = { class = "ticktick" },
    workspace = "special:agenda",
})

-- setup lefty special workspace
hl.window_rule({
    name  = "lefty-float",
    match = { workspace = "special:lefty" },
    float = true,
})

-- suppress maximize requests from all apps
hl.window_rule({
    name           = "suppress-maximize-events",
    match          = { class = ".*" },
    suppress_event = "maximize",
})

-- keep 1Password quick access focused
hl.window_rule({
    name         = "1password-quick-access-focus",
    match        = { title = "^Quick Access — 1Password$" },
    stay_focused = true,
})

-- launch apps automatically when special workspaces are opened empty
hl.workspace_rule({ workspace = "special:lefty",    on_created_empty = prog.editor })
hl.workspace_rule({ workspace = "special:emacs",    on_created_empty = prog.editor, animation = "slidefade -100%" })
hl.workspace_rule({ workspace = "special:openclaw", on_created_empty = prog.openclaw })
hl.workspace_rule({ workspace = "special:agenda",   on_created_empty = prog.agenda })
hl.workspace_rule({ workspace = "special:mail",     on_created_empty = prog.mail })
hl.workspace_rule({ workspace = "special:capture",  on_created_empty = prog.capture })

return M
