#!/bin/zsh
# <xbar.title>GitHub Actions runner</xbar.title>
# <xbar.version>v1.2</xbar.version>
# <xbar.author>boot2load</xbar.author>
# <xbar.author.github>boot2load</xbar.author.github>
# <xbar.desc>Status of the self-hosted GitHub Actions runners on this Mac, one dot each, with the time for a running or failed job: idle, running a job, last job failed, or offline. Reads each runner's own log; no network calls or tokens. Finds the runners by itself.</xbar.desc>
# <xbar.dependencies>zsh</xbar.dependencies>
# <xbar.abouturl>https://github.com/boot2load/load-ops</xbar.abouturl>
# <xbar.var>string(VAR_RUNNER_SERVICE=""): launchd labels of the runners to show, separated by spaces or commas. Empty: show every runner found.</xbar.var>
# <xbar.var>string(VAR_REPO_URL=""): Repository URL for the menu links. Empty: read it from each runner's settings.</xbar.var>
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
wanted=${VAR_RUNNER_SERVICE:-${RUNNER_SERVICE:-}}
repo_override=${VAR_REPO_URL:-${RUNNER_REPO_URL:-}}
[[ $wanted == *OWNER-REPO* ]] && wanted=''

loaded=$(launchctl list 2>/dev/null)
if [[ -n $wanted ]]; then
  services=( ${(s: :)${wanted//,/ }} )
else
  services=( ${(f)"$(print -r -- "$loaded" | awk '$3 ~ /^actions\.runner\./ { print $3 }' | sort)"} )
fi
services=( ${services:#} )

if (( ! $#services )); then
  print "🔨 | color=$GREY"
  print -- "---"
  print "No self-hosted runner service found | color=$GREY"
  print "Install one with ./svc.sh install in the runner folder"
  exit 0
fi

epoch() { date -j -u -f '%Y-%m-%d %H:%M:%SZ' "$1" +%s 2>/dev/null; }   # runner log stamps are UTC
when()  { date -r "$1" '+%b %-d %-I:%M %p'; }
mins()  { print "$(( $1 / 60 ))m"; }
ago()   { local s=$1; (( s < 0 )) && s=0   # short age for the menu bar: 8m, 3h, 2d
          if (( s < 3600 )); then print "$(( s / 60 ))m"; elif (( s < 172800 )); then print "$(( s / 3600 ))h"; else print "$(( s / 86400 ))d"; fi; }
now=$(date +%s)
procs=$(ps -axo command= 2>/dev/null)

# Read one runner into the r_* variables.
read_runner() {
  local svc=$1 plist=$HOME/Library/LaunchAgents/$1.plist start_line end_line
  r_name=${svc##*.}
  r_dir=$(plutil -extract WorkingDirectory raw -o - "$plist" 2>/dev/null)
  [[ -n $r_dir ]] || r_dir=$HOME/actions-runner
  r_log=$HOME/Library/Logs/$svc/stdout.log
  r_repo=$repo_override
  [[ -n $r_repo ]] || r_repo=$(grep -o '"gitHubUrl": *"[^"]*"' "$r_dir/.runner" 2>/dev/null | sed -E 's/.*"(https[^"]*)"/\1/')

  # Up only if this runner's own listener runs: another runner's must not count.
  r_up=false
  print -r -- "$procs" | grep -qF -- "$r_dir/bin/Runner.Listener" && r_up=true

  start_line=$(grep -E 'Running job: ' "$r_log" 2>/dev/null | tail -1)
  end_line=$(grep -E 'completed with result: ' "$r_log" 2>/dev/null | tail -1)
  r_start=$(epoch "${start_line[1,20]}")
  r_end=$(epoch "${end_line[1,20]}")
  r_job=${start_line##*Running job: }
  r_result=${end_line##*completed with result: }

  if [[ $r_up != true ]]; then r_state=offline r_dot=⚪
  elif [[ -n $r_start ]] && (( r_start > ${r_end:-0} )); then r_state=running r_dot=🟡
  elif [[ $r_result == *(#i)(fail|cancel)* ]]; then r_state=failed r_dot=🔴
  else r_state=idle r_dot=🟢
  fi
}

# Print one runner's details; $1 is the submenu prefix ('' or '--').
details() {
  local p=$1 line t r j c
  case $r_state in
    offline)
      print -r -- "${p}Runner offline | color=$RED"
      print -r -- "${p}Start runner | bash=/bin/zsh param1=-c param2=\"cd '$r_dir' && ./svc.sh start\" terminal=false refresh=true" ;;
    running)
      print -r -- "${p}Running: $r_job | color=$AMBER"
      print -r -- "${p}Started $(when $r_start) · $(mins $(( now - r_start ))) so far" ;;
    failed)
      print -r -- "${p}Last job: $r_result | color=$RED"
      print -r -- "${p}$r_job"
      [[ -n $r_end ]] && print -r -- "${p}Finished $(when $r_end)" ;;
    idle)
      print -r -- "${p}Idle | color=$GREEN"
      if [[ -n $r_result ]]; then
        print -r -- "${p}Last job: $r_result"
        print -r -- "${p}$r_job"
        [[ -n $r_end && -n $r_start ]] && print -r -- "${p}Finished $(when $r_end) · took $(mins $(( r_end - r_start )))"
      else
        print -r -- "${p}No jobs yet"
      fi ;;
  esac
  print -- "${p}---"
  print -r -- "${p}Runner: $r_name | size=11 color=$GREY"
  print -r -- "${p}Recent jobs"
  grep -E 'completed with result: ' "$r_log" 2>/dev/null | tail -5 | while IFS= read -r line; do
    t=$(epoch "${line[1,20]}") r=${line##*completed with result: } j=${${line#*: Job }%% completed with result:*}
    c=$GREEN; [[ $r == *(#i)(fail|cancel)* ]] && c=$RED
    print -r -- "${p}--$(when $t) · $r · $j | color=$c"
  done
  print -r -- "${p}Open runner log | bash=/usr/bin/open param1=-a param2=Console param3=$r_log terminal=false"
  if [[ -n $r_repo ]]; then
    print -r -- "${p}Actions runs | href=$r_repo/actions"
    print -r -- "${p}Runner settings | href=$r_repo/settings/actions/runners"
  fi
}

# Menu bar: per runner, in name order, its dot, plus how long it has been running
# or since its job failed. Idle and offline: dot only.
parts=()
for svc in $services; do
  read_runner $svc
  case $r_state in
    running)     parts+=( "$r_dot$(ago $(( now - r_start )))" ) ;;
    failed)      [[ -n $r_end ]] && parts+=( "$r_dot$(ago $(( now - r_end )))" ) || parts+=( $r_dot ) ;;
    *)           parts+=( $r_dot ) ;;
  esac
done
print -r -- "🔨 ${(j: :)parts}"
print -- "---"

if (( $#services == 1 )); then
  read_runner $services[1]
  details ''
else
  for svc in $services; do
    read_runner $svc
    label=$r_state
    [[ $r_state == running ]] && label+=" $(ago $(( now - r_start )))"
    [[ $r_state == (idle|failed) && -n $r_end ]] && label+=" $(ago $(( now - r_end )))"
    print -r -- "$r_dot $r_name · $label"
    details '--'
  done
fi
print -- "---"
print "Refresh | refresh=true"
