-- app lancher

local function mouse_focus(app_name)
  local app = hs.application.find(app_name)
  if app then
    -- App is already running, focus and move mouse
    app:activate()
    local window = app:mainWindow()
    if window then
      local frame = window:frame()
      hs.mouse.absolutePosition({ x = frame.x + frame.w / 2, y = frame.y + frame.h / 2 })
    end
  else
    -- App not running, launch it
    hs.application.open(app_name)
  end
end

local function mouse_focus_cycle(app_name)
  local app = hs.application.find(app_name)

  if app then
    local windows = app:allWindows()

    if #windows > 1 then
      local focusedWindow = app:focusedWindow()
      local nextWindow = nil

      for i, window in ipairs(windows) do
        if window == focusedWindow then
          nextWindow = windows[(i % #windows) + 1]
          break
        end
      end
      if not nextWindow then
        nextWindow = windows[1]
      end
      -- smalle bugs
      nextWindow:focus()
      local frame = nextWindow:frame()
      hs.mouse.absolutePosition({ x = frame.x + frame.w / 2, y = frame.y + frame.h / 2 })
    else
      -- Single window
      app:activate()
      local window = app:mainWindow()
      if window then
        local frame = window:frame()
        hs.mouse.absolutePosition({ x = frame.x + frame.w / 2, y = frame.y + frame.h / 2 })
      end
    end
  else
    -- Launch app
    hs.application.open(app_name)
  end
end

-- hs.hotkey.bind({ "cmd" }, "1", function()
--   mouse_focus("Warp")
-- end)

-- hs.hotkey.bind({ "cmd" }, "1", function()
--   mouse_focus("Ghostty")
-- end)

hs.hotkey.bind({ "cmd" }, "1", function()
  mouse_focus_cycle("Wezterm")
end)

hs.hotkey.bind({ "cmd" }, "2", function()
  mouse_focus_cycle("Brave Browser")
end)

hs.hotkey.bind({ "cmd" }, "3", function()
  mouse_focus_cycle("Obsidian")
end)

hs.hotkey.bind({ "cmd" }, "4", function()
  mouse_focus_cycle("Finder")
end)

hs.hotkey.bind({ "cmd" }, "6", function()
  mouse_focus_cycle("Clion")
end)

hs.hotkey.bind({ "cmd" }, "7", function()
  mouse_focus_cycle("Zed")
end)

hs.hotkey.bind({ "cmd", "shift" }, "7", function()
  mouse_focus_cycle("Code")
end)

hs.hotkey.bind({ "cmd" }, "8", function()
  mouse_focus_cycle("rider")
end)

-- hs.hotkey.bind({ "cmd" }, "9", function()
--   mouse_focus_cycle("clion")
-- end)

-- window snapping

-- Move instantly so the mouse lands on the window's final position
hs.window.animationDuration = 0

local function snap(unit)
  local window = hs.window.focusedWindow()
  if not window then
    return
  end
  window:moveToUnit(unit)
  local frame = window:frame()
  hs.mouse.absolutePosition({ x = frame.x + frame.w / 2, y = frame.y + frame.h / 2 })
end

hs.hotkey.bind({ "cmd", "shift" }, "h", function()
  snap({ 0, 0, 0.5, 1 })
end)

hs.hotkey.bind({ "cmd", "shift" }, "l", function()
  snap({ 0.5, 0, 0.5, 1 })
end)

hs.hotkey.bind({ "cmd", "shift" }, "k", function()
  snap({ 0, 0, 1, 0.5 })
end)

hs.hotkey.bind({ "cmd", "shift" }, "j", function()
  snap({ 0, 0.5, 1, 0.5 })
end)

hs.hotkey.bind({ "cmd", "shift" }, "return", function()
  snap({ 0.025, 0.025, 0.95, 0.95 })
end)

hs.hotkey.bind({ "cmd", "ctrl" }, "return", function()
  snap({ 0.25, 0.25, 0.5, 0.5 })
end)

hs.hotkey.bind({ "cmd" }, "return", function()
  snap({ 0, 0, 1, 1 })
end)

-- Auto-reload config when file changes
hs.pathwatcher.new(os.getenv("HOME") .. "/.hammerspoon/", hs.reload):start()
