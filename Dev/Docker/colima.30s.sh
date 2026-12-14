#!/bin/zsh
# <xbar.title>Colima</xbar.title>
# <xbar.version>v1.1</xbar.version>
# <xbar.author>boot2load</xbar.author>
# <xbar.author.github>boot2load</xbar.author.github>
# <xbar.desc>Colima VM status, resources and running containers, with start, stop and restart.</xbar.desc>
# <xbar.dependencies>zsh,colima</xbar.dependencies>
# <xbar.abouturl>https://github.com/boot2load/load-ops</xbar.abouturl>
# <swiftbar.hideAbout>true</swiftbar.hideAbout>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
#
# Single file: copy it into any SwiftBar or xbar plugin folder.

export PATH="/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
GREEN='#30d158' GREY='#8a8a8a'
colima=$(command -v colima)

if [[ -z $colima ]]; then
  print "Colima | sfimage=shippingbox sfcolor=$GREY color=$GREY"
  print -- "---"
  print "Colima is not installed | color=$GREY"
  print "brew install colima docker | font=Menlo size=12"
elif $colima status >/dev/null 2>&1; then
  info=$($colima list --json 2>/dev/null | head -1)
  field() { print -r -- "$info" | plutil -extract "$1" raw -o - - 2>/dev/null; }
  gib()   { print $(( ${1:-0} / 1073741824 )); }
  containers=$(command -v docker >/dev/null && docker ps -q 2>/dev/null | wc -l | tr -d ' ')
  print "Colima ${containers:-} | sfimage=shippingbox.fill sfcolor=$GREEN"
  print -- "---"
  print "Running · $(field runtime) · $(field arch) | color=$GREEN"
  print "$(field cpus) CPU · $(gib $(field memory)) GB RAM · $(gib $(field disk)) GB disk"
  print "Containers running: ${containers:-?}"
  print -- "---"
  print "Stop | bash=$colima param1=stop terminal=false refresh=true"
  print "Restart | bash=$colima param1=restart terminal=false refresh=true"
else
  print "Colima | sfimage=shippingbox sfcolor=$GREY"
  print -- "---"
  print "Stopped | color=$GREY"
  print "Start | bash=$colima param1=start terminal=false refresh=true"
fi
print -- "---"
print "Refresh | refresh=true"
