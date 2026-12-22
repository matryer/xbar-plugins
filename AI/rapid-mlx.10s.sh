#!/usr/bin/env bash

# <xbar.title>Rapid-MLX Server Status</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Raullen Chai</xbar.author>
# <xbar.author.github>raullenchai</xbar.author.github>
# <xbar.desc>Status of a local Rapid-MLX server (OpenAI-compatible LLM inference on Apple Silicon): loaded model, readiness, active and queued requests, generation and prompt tokens/s, and Metal memory. Offers to start the server in Terminal when it is down.</xbar.desc>
# <xbar.dependencies>curl,rapid-mlx</xbar.dependencies>
# <xbar.abouturl>https://github.com/raullenchai/Rapid-MLX</xbar.abouturl>
# <xbar.var>string(VAR_BASE_URL="http://127.0.0.1:8000"): Server address, without /v1.</xbar.var>
# <xbar.var>string(VAR_API_KEY=""): API key, only if the server was started with --api-key.</xbar.var>
# <xbar.var>string(VAR_MODEL="qwen3.5-4b-4bit"): Model alias or Hugging Face id used by "Start server".</xbar.var>

# Only the local server is queried. /health needs no key; /v1/status (throughput,
# queue, memory) needs VAR_API_KEY when the server enforces one.

export PATH="/opt/homebrew/bin:/usr/local/bin:$HOME/.local/bin:$PATH"

BASE="${VAR_BASE_URL:-http://127.0.0.1:8000}"
BASE="${BASE%/}"
BASE="${BASE%/v1}"
MODEL="${VAR_MODEL:-qwen3.5-4b-4bit}"
PORT=$(printf '%s' "$BASE" | sed -nE 's#^[a-z]+://[^/:]+:([0-9]+).*#\1#p')
PORT="${PORT:-8000}"

if [ "$1" = "copy-url" ]; then
  printf '%s' "$BASE/v1" | pbcopy
  exit 0
fi

TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

# plutil ships with macOS and reads JSON, so no jq is needed.
get() { plutil -extract "$2" raw -o - "$TMP/$1.json" 2>/dev/null; }
fmt1() { printf '%.1f' "${1:-0}" 2>/dev/null || echo "$1"; }

if ! curl -fs --max-time 3 "$BASE/health" -o "$TMP/health.json"; then
  echo "MLX ○ | color=gray"
  echo "---"
  echo "Rapid-MLX is not running at $BASE | color=gray"
  if bin=$(command -v rapid-mlx); then
    echo "Start server: rapid-mlx serve $MODEL --port $PORT | shell=$bin param1=serve param2=$MODEL param3=--port param4=$PORT terminal=true"
  else
    echo "Install Rapid-MLX: brew install rapid-mlx | href=https://github.com/raullenchai/Rapid-MLX#install"
  fi
  echo "Refresh | refresh=true"
  exit 0
fi

model=$(get health model_name)
ready=$(get health ready)
[ -z "$ready" ] && ready=$(get health model_loaded)  # older servers have no "ready"
state=$(get health state)

if [ "$ready" != "true" ]; then
  echo "MLX … | color=orange"
  echo "---"
  echo "Rapid-MLX is starting (${state:-loading}) | color=orange"
  [ -n "$model" ] && echo "Model: $model"
  echo "Refresh | refresh=true"
  exit 0
fi

auth=()
[ -n "$VAR_API_KEY" ] && auth=(-H "Authorization: Bearer $VAR_API_KEY")
if curl -fs --max-time 3 "${auth[@]}" "$BASE/v1/status" -o "$TMP/status.json"; then
  running=$(get status num_running)
  waiting=$(get status num_waiting)
  if [ "${running:-0}" -gt 0 ]; then
    echo "MLX ▶ $running | color=#2e9d5b"
  else
    echo "MLX ● | color=#2e9d5b"
  fi
  echo "---"
  echo "Model: $model"
  echo "Requests: ${running:-0} running, ${waiting:-0} waiting"
  echo "Generation: $(fmt1 "$(get status generation_tps)") tok/s"
  echo "Prompt: $(fmt1 "$(get status prompt_tps)") tok/s"
  echo "Served: $(get status total_requests_processed) requests"
  active=$(get status metal.active_memory_gb)
  peak=$(get status metal.peak_memory_gb)
  [ -n "$active" ] && echo "Metal memory: $(fmt1 "$active") GB (peak $(fmt1 "$peak") GB)"
  uptime=$(get status uptime_s)
  [ -n "$uptime" ] && echo "Uptime: $(( ${uptime%%.*} / 3600 ))h $(( ${uptime%%.*} % 3600 / 60 ))m"
else
  echo "MLX ● | color=#2e9d5b"
  echo "---"
  echo "Model: $model"
  echo "Live stats need VAR_API_KEY (server uses --api-key) | color=gray"
fi

echo "---"
if [ "$(get health update_available)" = "true" ]; then
  echo "Update available: $(get health latest_version) | href=https://github.com/raullenchai/Rapid-MLX/releases"
fi
echo "Copy API base URL ($BASE/v1) | shell=\"$0\" param1=copy-url terminal=false"
echo "Open API docs | href=$BASE/docs"
echo "Refresh | refresh=true"
