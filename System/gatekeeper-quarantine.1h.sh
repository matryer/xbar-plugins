#!/usr/bin/env bash

# <xbar.title>Gatekeeper Quarantine Status</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Mac App Index</xbar.author>
# <xbar.author.github>nyyhao</xbar.author.github>
# <xbar.desc>Monitors macOS Gatekeeper assessment status and lists apps in /Applications or ~/Downloads carrying com.apple.quarantine flags, along with Apple Silicon/Universal architecture summaries.</xbar.desc>
# <xbar.dependencies>bash</xbar.dependencies>
# <xbar.abouturl>https://macappindex.com/gatekeeper-watch</xbar.abouturl>

set -u

gk_status="$(/usr/sbin/spctl --status 2>&1 || true)"
quarantined=()

for dir in "/Applications" "$HOME/Applications" "$HOME/Downloads"; do
  [ -d "$dir" ] || continue
  while IFS= read -r -d '' app; do
    if /usr/bin/xattr -p com.apple.quarantine "$app" >/dev/null 2>&1; then
      quarantined+=("$app")
    fi
  done < <(/usr/bin/find "$dir" -maxdepth 2 -name "*.app" -print0 2>/dev/null)
done

count="${#quarantined[@]}"

if [[ "$gk_status" == *"assessments enabled"* ]]; then
  if [ "$count" -eq 0 ]; then
    echo "GK: OK"
  else
    echo "GK: $count Q"
  fi
else
  echo "GK: OFF"
fi

echo "---"
echo "Gatekeeper: $gk_status"
echo "Quarantined .app bundles: $count"
echo "---"

if [ "$count" -eq 0 ]; then
  echo "No quarantined apps found in /Applications or ~/Downloads"
else
  for app in "${quarantined[@]:0:15}"; do
    name="$(basename "$app")"
    exe_rel="$(/usr/libexec/PlistBuddy -c 'Print :CFBundleExecutable' "$app/Contents/Info.plist" 2>/dev/null || true)"
    arch="unknown"
    if [ -n "$exe_rel" ] && [ -f "$app/Contents/MacOS/$exe_rel" ]; then
      arch="$(/usr/bin/lipo -archs "$app/Contents/MacOS/$exe_rel" 2>/dev/null || echo unknown)"
    fi
    echo "$name [$arch] | bash=/usr/bin/open param1=-R param2=\"$app\" terminal=false"
  done
fi

echo "---"
echo "GatekeeperWatch Full App | href=https://macappindex.com/gatekeeper-watch"
echo "Refresh | refresh=true"
