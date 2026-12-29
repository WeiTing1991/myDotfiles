#!/usr/bin/env bash
# Called from Claude Code hooks (~/.claude/settings.json) to publish the
# session state as a WezTerm user var, read by tabbar.lua and statusbar.lua.
# Usage: claude-state.sh <working|waiting|idle|off>

value=$(printf %s "$1" | base64 | tr -d '\n')
seq=$(printf '\033]1337;SetUserVar=claude_state=%s\007' "$value")

# tmux swallows OSC sequences unless wrapped for passthrough
# (needs allow-passthrough on, set in .tmux.conf).
if [[ -n "$TMUX" ]]; then
  seq=$(printf '\033Ptmux;\033%s\033\\' "$seq")
fi

# Hook stdout is captured by Claude Code, so write to the terminal directly.
printf %s "$seq" >/dev/tty 2>/dev/null
exit 0
