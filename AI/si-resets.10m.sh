#!/usr/bin/env bash

# <xbar.title>SI Resets</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>SI Resets</xbar.author>
# <xbar.author.github>legitimate-apps</xbar.author.github>
# <xbar.desc>Global usage-limit resets for Claude Code, Codex, Gemini, Grok, Kimi, Qwen, GLM and Muse Code: days since each one last reset everyone's limits, and any banked reset you can still claim. Free public API, no key. Data: si-resets.com</xbar.desc>
# <xbar.dependencies>curl</xbar.dependencies>
# <xbar.abouturl>https://si-resets.com/api/docs</xbar.abouturl>
# <xbar.var>select(VAR_PIN="latest"): Menu bar shows the most recent reset (latest) or one tool. [latest, claude, codex, gemini, grok, kimi, qwen, glm, musecode]</xbar.var>

# These are the vendor-wide resets a company announces, not your own 5-hour or weekly window.
# The API is cached for 5 minutes, so the 10-minute refresh is plenty.

API="https://si-resets.com/api/v1/trackers"
UA="xbar-si-resets/1.0 (+https://github.com/matryer/xbar-plugins)"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
F="$TMP/trackers.json"

# plutil ships with macOS and reads JSON, so no jq is needed.
get() { plutil -extract "$1" raw -o - "$F" 2>/dev/null; }
ago() { case "${1%%.*}" in "") echo "no reset yet" ;; 0) echo "reset today" ;; 1) echo "reset 1 day ago" ;; *) echo "reset ${1%%.*} days ago" ;; esac; }
short() { case "${1%%.*}" in "") echo "–" ;; 0) echo "today" ;; *) echo "${1%%.*}d" ;; esac; }

if ! curl -fs --max-time 10 -A "$UA" "$API" -o "$F"; then
  echo "↻ ?"
  echo "---"
  echo "si-resets.com is unreachable | color=red"
  echo "Refresh | refresh=true"
  exit 0
fi

n=$(get data)
now=$(date -u +%s)
pin="${VAR_PIN:-latest}"
best=""; best_days=""; lines=(); banked=()

for ((i = 0; i < ${n:-0}; i++)); do
  id=$(get "data.$i.id")
  name=$(get "data.$i.name"); name="${name% Resets}"
  url=$(get "data.$i.url")
  days=$(get "data.$i.stats.days_since_last")
  type=$(get "data.$i.latest_reset.reset_type")
  until=$(get "data.$i.latest_reset.usable_until")
  lines+=("$name: $(ago "$days")${type:+ ($type)} | href=${url}?ref=xbar")
  if [ -n "$until" ]; then
    t=$(date -j -u -f "%Y-%m-%dT%H:%M:%S" "${until%%.*}" +%s 2>/dev/null)
    if [ -n "$t" ] && [ "$t" -gt "$now" ]; then
      banked+=("$name: banked reset, use it by $(date -j -u -r "$t" "+%b %-d") | color=#2da44e href=${url}?ref=xbar")
    fi
  fi
  if [ "$pin" = "$id" ]; then
    best="$name"; best_days="$days"
  elif [ "$pin" = "latest" ] && [ -n "$days" ] && { [ -z "$best_days" ] || [ "${days%%.*}" -lt "${best_days%%.*}" ]; }; then
    best="$name"; best_days="$days"
  fi
done

echo "↻ ${best:-SI} $(short "$best_days")"
echo "---"
echo "Global usage-limit resets | size=12 disabled=true"
for l in "${lines[@]}"; do echo "$l"; done
if [ ${#banked[@]} -gt 0 ]; then
  echo "---"
  for l in "${banked[@]}"; do echo "$l"; done
fi
echo "---"
echo "Your own 5-hour or weekly window is in each tool's settings | size=11 disabled=true"
echo "Open si-resets.com | href=https://si-resets.com/?ref=xbar"
echo "Data: si-resets.com API | href=https://si-resets.com/api/docs?ref=xbar size=11"
echo "Refresh | refresh=true"
