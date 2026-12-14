#!/bin/zsh
# <xbar.title>GitHub Actions runner</xbar.title>
# <xbar.version>v1.1</xbar.version>
# <xbar.author>boot2load</xbar.author>
# <xbar.author.github>boot2load</xbar.author.github>
# <xbar.desc>Status of a self-hosted GitHub Actions runner: idle, running a job, last job failed, or offline. Reads the runner's own log; no network calls or tokens. Finds the runner by itself.</xbar.desc>
# <xbar.dependencies>zsh</xbar.dependencies>
# <xbar.abouturl>https://github.com/boot2load/load-ops</xbar.abouturl>
# <xbar.var>string(VAR_RUNNER_SERVICE=""): launchd label of the runner service. Empty: use the first runner found.</xbar.var>
# <xbar.var>string(VAR_REPO_URL=""): Repository URL for the menu links. Empty: read it from the runner's settings.</xbar.var>
# <swiftbar.hideAbout>true</swiftbar.hideAbout>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
# <swiftbar.hideLastUpdated>true</swiftbar.hideLastUpdated>
# <swiftbar.hideDisablePlugin>true</swiftbar.hideDisablePlugin>
#
# Single file: copy it into any SwiftBar or xbar plugin folder.

export PATH="/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
setopt extendedglob
GREEN='#30d158' AMBER='#ffd60a' RED='#ff453a' GREY='#8a8a8a'

# Settings: load-ops config file (if any), then xbar variables, then detection.
CONFIG=${LOADOPS_CONFIG:-$HOME/.config/load-ops/config.sh}
[[ -f $CONFIG ]] && source "$CONFIG" 2>/dev/null
service=${VAR_RUNNER_SERVICE:-${RUNNER_SERVICE:-}}
repo_url=${VAR_REPO_URL:-${RUNNER_REPO_URL:-}}
[[ $service == *OWNER-REPO* ]] && service=''
[[ -n $service ]] || service=$(launchctl list 2>/dev/null | awk '$3 ~ /^actions\.runner\./ { print $3; exit }')

if [[ -z $service ]]; then
  print "🔨 | color=$GREY"
  print -- "---"
  print "No self-hosted runner service found | color=$GREY"
  print "Install one with ./svc.sh install in the runner folder"
  exit 0
fi

plist=$HOME/Library/LaunchAgents/$service.plist
runner_dir=$(plutil -extract WorkingDirectory raw -o - "$plist" 2>/dev/null)
[[ -n $runner_dir ]] || runner_dir=$HOME/actions-runner
log=$HOME/Library/Logs/$service/stdout.log
[[ -n $repo_url ]] || repo_url=$(grep -o '"gitHubUrl": *"[^"]*"' "$runner_dir/.runner" 2>/dev/null | sed -E 's/.*"(https[^"]*)"/\1/')

epoch() { date -j -u -f '%Y-%m-%d %H:%M:%SZ' "$1" +%s 2>/dev/null; }   # runner log stamps are UTC
when()  { date -r "$1" '+%b %-d %-I:%M %p'; }
mins()  { print "$(( $1 / 60 ))m"; }

up=false
launchctl list 2>/dev/null | grep -q "$service" && pgrep -f Runner.Listener >/dev/null && up=true

start_line=$(grep -E 'Running job: ' "$log" 2>/dev/null | tail -1)
end_line=$(grep -E 'completed with result: ' "$log" 2>/dev/null | tail -1)
start=$(epoch "${start_line[1,20]}")
end=$(epoch "${end_line[1,20]}")
job=${start_line##*Running job: }
result=${end_line##*completed with result: }
now=$(date +%s)

if [[ $up != true ]]; then
  print "🔨⚪"
  print -- "---"
  print "Runner offline | color=$RED"
  print "Start runner | bash=/bin/zsh param1=-c param2=\"cd '$runner_dir' && ./svc.sh start\" terminal=false refresh=true"
elif [[ -n $start ]] && (( start > ${end:-0} )); then
  print "🔨🟡 $(mins $(( now - start )))"
  print -- "---"
  print -r -- "Running: $job | color=$AMBER"
  print "Started $(when $start) · $(mins $(( now - start ))) so far"
elif [[ $result == *(#i)(fail|cancel)* ]]; then
  print "🔨🔴"
  print -- "---"
  print -r -- "Last job: $result | color=$RED"
  print -r -- "$job"
  [[ -n $end ]] && print "Finished $(when $end)"
else
  print "🔨🟢"
  print -- "---"
  print "Idle | color=$GREEN"
  if [[ -n $result ]]; then
    print -r -- "Last job: $result"
    print -r -- "$job"
    [[ -n $end && -n $start ]] && print "Finished $(when $end) · took $(mins $(( end - start )))"
  else
    print "No jobs yet"
  fi
fi

print -- "---"
print "Runner: ${service##*.} | size=11 color=$GREY"
print "Recent jobs"
grep -E 'completed with result: ' "$log" 2>/dev/null | tail -5 | while IFS= read -r line; do
  t=$(epoch "${line[1,20]}") r=${line##*completed with result: } j=${${line#*: Job }%% completed with result:*}
  c=$GREEN; [[ $r == *(#i)(fail|cancel)* ]] && c=$RED
  print -r -- "--$(when $t) · $r · $j | color=$c"
done
print "Open runner log | bash=/usr/bin/open param1=-a param2=Console param3=$log terminal=false"
if [[ -n $repo_url ]]; then
  print "Actions runs | href=$repo_url/actions"
  print "Runner settings | href=$repo_url/settings/actions/runners"
fi
print "Refresh | refresh=true"
