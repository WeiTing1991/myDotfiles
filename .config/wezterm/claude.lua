local wezterm = require("wezterm")
local act = wezterm.action

-- Claude Code sessions: state shared by tabbar.lua / statusbar.lua, plus a
-- picker that jumps to any pane running Claude, in any window or workspace.
-- State comes from the claude_state user var set by claude-state.sh (hooks in
-- ~/.claude/settings.json).
local M = {}

-- Display order: the ones that need you first. `ansi` indexes the scheme's
-- ansi palette (2 red, 3 green, 4 yellow).
M.STATE_ORDER = { "waiting", "working", "idle" }
M.STATES = {
  waiting = { glyph = "!", ansi = 2 },
  working = { glyph = "*", ansi = 4 },
  idle = { glyph = "-", ansi = 3 },
}

local RANK = {}
for i, state in ipairs(M.STATE_ORDER) do
  RANK[state] = i
end
local RANK_UNKNOWN = #M.STATE_ORDER + 1

local function basename(path)
  return path and path:match("([^/\\]+)[/\\]?$") or path
end

-- Hook state when there is one. Otherwise fall back to the foreground process
-- so sessions started before the hooks existed still show up (state unknown).
-- The fallback can't see through tmux: there the foreground process is tmux.
local function pane_state(pane)
  local state = pane:get_user_vars().claude_state
  if M.STATES[state] then
    return state
  end
  local process = basename(pane:get_foreground_process_name() or "")
  if process == "claude" then
    return "running"
  end
end

-- Every Claude pane across all windows, needs-you-first.
function M.sessions()
  local found = {}
  for _, mux_window in ipairs(wezterm.mux.all_windows()) do
    local workspace = mux_window:get_workspace()
    for tab_index, tab in ipairs(mux_window:tabs()) do
      for _, pane in ipairs(tab:panes()) do
        local state = pane_state(pane)
        if state then
          table.insert(found, {
            pane = pane,
            tab = tab,
            tab_index = tab_index - 1,
            workspace = workspace,
            state = state,
          })
        end
      end
    end
  end
  table.sort(found, function(a, b)
    local ra, rb = RANK[a.state] or RANK_UNKNOWN, RANK[b.state] or RANK_UNKNOWN
    if ra ~= rb then return ra < rb end
    return a.pane:pane_id() < b.pane:pane_id()
  end)
  return found
end

local function focus(window, pane, session)
  if session.workspace ~= window:active_workspace() then
    window:perform_action(act.SwitchToWorkspace({ name = session.workspace }), pane)
  end
  session.tab:activate()
  session.pane:activate()
end

local function label(session)
  local spec = M.STATES[session.state]
  local cwd = session.pane:get_current_working_dir()
  local where = cwd and basename(cwd.file_path) or session.pane:get_title()
  return string.format("%s %-8s %s  [%s / tab %d]",
    spec and spec.glyph or "?", session.state, where,
    session.workspace, session.tab_index)
end

local function pick_session(window, pane)
  local sessions = M.sessions()
  if #sessions == 0 then
    window:toast_notification("wezterm", "No Claude sessions found", nil, 3000)
    return
  end

  local by_id, choices = {}, {}
  for _, session in ipairs(sessions) do
    local id = tostring(session.pane:pane_id())
    by_id[id] = session
    table.insert(choices, { label = label(session), id = id })
  end

  window:perform_action(
    act.InputSelector({
      title = "Claude Sessions",
      choices = choices,
      fuzzy = true,
      action = wezterm.action_callback(function(w, p, id)
        if id and by_id[id] then
          focus(w, p, by_id[id])
        end
      end),
    }),
    pane
  )
end

-- Straight to the first session waiting on you.
local function jump_waiting(window, pane)
  for _, session in ipairs(M.sessions()) do
    if session.state == "waiting" then
      focus(window, pane, session)
      return
    end
  end
  window:toast_notification("wezterm", "No Claude session is waiting", nil, 3000)
end

M.keys = {
  { key = "a", mods = "LEADER", action = wezterm.action_callback(pick_session) },
  { key = "A", mods = "LEADER", action = wezterm.action_callback(jump_waiting) },
}

return M
