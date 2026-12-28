#!/usr/bin/env bash
#  <xbar.title>SupaBird scheduled posts</xbar.title>
#  <xbar.version>v1.0</xbar.version>
#  <xbar.author>Farid Sukurov</xbar.author>
#  <xbar.author.github>Farid18baku</xbar.author.github>
#  <xbar.desc>Your scheduled SupaBird posts in the menu bar, and "Save clipboard as draft". Never posts anything. SupaBird is a paid app with a free trial.</xbar.desc>
#  <xbar.image>https://raw.githubusercontent.com/Farid18baku/supabird-mcp/6c49dd3ab14fc056eb4bffbd0800107c51604d6f/docs/integrations/img/xbar-menu.png</xbar.image>
#  <xbar.dependencies>bash</xbar.dependencies>
#  <xbar.abouturl>https://supabird.io</xbar.abouturl>
#
# Uses only what macOS ships: bash, curl, security, osascript, pbpaste.
# The API key is kept in the macOS Keychain (choose "Set API key…" in the menu),
# not in this file and not in an xbar variables file.

API="https://api.supabird.io/v1"
APP="https://x.supabird.io"
SERVICE="supabird-api-key"
ICON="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"

export PATH="$PATH:/usr/bin:/bin:/usr/sbin:/sbin"
export LANG="en_US.UTF-8" LC_ALL="en_US.UTF-8" # pbpaste needs this to keep non-ASCII text

# The menu needs the full path (xbar starts plugins as "./name"). It goes into a menu
# parameter, so quote it with a quote it doesn't contain.
SELF="$0"
case "$SELF" in /*) ;; *) SELF="$PWD/${SELF#./}" ;; esac
case "$SELF" in *'"'*) SELF_PARAM="'$SELF'" ;; *) SELF_PARAM="\"$SELF\"" ;; esac

# JavaScript helpers, run by osascript. Data always arrives on stdin, never inside the code.
JS_LIB='
ObjC.import("Foundation");
function stdin() {
  var data = $.NSFileHandle.fileHandleWithStandardInput.readDataToEndOfFile;
  var s = $.NSString.alloc.initWithDataEncoding(data, $.NSUTF8StringEncoding);
  return s.isNil() ? "" : ObjC.unwrap(s);
}
function app() {
  var a = Application.currentApplication();
  a.includeStandardAdditions = true;
  return a;
}
'

# Turns the scheduled list into menu lines. Post text is untrusted: "|" would start
# menu parameters and a newline would start a new menu item, so both are replaced.
JS_MENU='
function clean(v) {
  return String(v == null ? "" : v)
    .replace(/[\u0000-\u001f\u007f-\u009f\u2028\u2029\u200e\u200f\u202a-\u202e\u2066-\u2069]/g, " ")
    .replace(/\|/g, "¦").trim();
}
function two(n) { return (n < 10 ? "0" : "") + n; }
var DAYS = ["Sun","Mon","Tue","Wed","Thu","Fri","Sat"];
var MONTHS = ["Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"];
var NAMES = {x:"X", linkedin:"LinkedIn", threads:"Threads", bluesky:"Bluesky", instagram:"Instagram", tiktok:"TikTok", facebook:"Facebook"};
function time(d) { return two(d.getHours()) + ":" + two(d.getMinutes()); }
function day(d) { return DAYS[d.getDay()] + " " + d.getDate() + " " + MONTHS[d.getMonth()]; }
function short(d) {
  var now = new Date();
  if (d.toDateString() === now.toDateString()) return time(d);
  if (d - now < 6 * 86400000) return DAYS[d.getDay()] + " " + time(d);
  return d.getDate() + " " + MONTHS[d.getMonth()];
}
function run(argv) {
  var icon = argv[0], appUrl = argv[1], extra = argv[2], page;
  try { page = JSON.parse(stdin()); } catch (e) { page = null; }
  if (!page || !Array.isArray(page.data)) {
    return "! | image=" + icon + "\n---\nSupaBird sent an unexpected answer";
  }
  var posts = page.data.filter(function (p) { return p; }).map(function (p) {
    var d = p.scheduled_at ? new Date(p.scheduled_at) : null;
    return {p: p, d: d && !isNaN(d) ? d : null};
  }).sort(function (a, b) { return (a.d ? +a.d : Infinity) - (b.d ? +b.d : Infinity); });
  var plain = " emojize=false ansi=false" + extra;
  // SwiftBar (extra is set) reads backslashes in titles as escapes, so double them there.
  var lit = function (s) { return extra ? s.replace(/\\/g, "\\\\") : s; };
  var out = [(posts.length && posts[0].d ? short(posts[0].d) : String(posts.length)) + " | image=" + icon, "---"];
  if (!posts.length) out.push("Nothing is scheduled");
  posts.slice(0, 10).forEach(function (it) {
    var p = it.p;
    var networks = (p.networks || []).map(function (n) { return NAMES[n] || clean(n); }).join(", ");
    var first = clean(String(p.text || "").trim().split(/[\r\n\u2028\u2029]/)[0]) || "(no text)";
    // A line starting with "--" is a submenu or a separator, so swap leading hyphens for dashes.
    first = first.replace(/^-+/, function (m) { return m.replace(/-/g, "–"); });
    if (first.length > 60) first = Array.from(first).slice(0, 59).join("") + "…";
    var tags = (p.kind === "repost" ? " (repost)" : "") + (p.status === "scheduled_not_confirmed" ? " (not confirmed)" : "");
    var set = p.social_set && p.social_set.name ? clean(p.social_set.name) + " · " : "";
    out.push(lit((it.d ? day(it.d) + " " + time(it.d) : "No time set") + " · " + set + networks + tags) + " | href=" + appUrl + " size=11 color=#808080" + plain);
    out.push(lit(first) + " | href=" + appUrl + plain);
  });
  if (posts.length > 10) out.push((posts.length - 10) + " more in SupaBird | href=" + appUrl);
  if (page.has_more) out.push("Only your 100 most recently created posts are read | size=11");
  return out.join("\n");
}
'

js() { local code="$1"; shift; osascript -l JavaScript -e "$JS_LIB$code" "$@"; }

# Show a message after a click.
say() {
  printf '%s' "$1" | js 'function run() { var a = app(); a.activate(); a.displayDialog(stdin(), {withTitle: "SupaBird", buttons: ["OK"], defaultButton: "OK", givingUpAfter: 20}); }' >/dev/null
}

read_key() {
  local key
  key=$(security find-generic-password -s "$SERVICE" -w 2>/dev/null) || return 1
  [[ $key =~ ^[A-Za-z0-9_.-]+$ ]] || return 1
  printf '%s' "$key"
}

# request METHOD PATH [body on stdin]. Sets STATUS and BODY. The key reaches curl
# through a file descriptor, so it never shows up in the process list.
request() {
  local out data=()
  [ "$1" = POST ] && data=(-H "Content-Type: application/json" --data-binary @-)
  out=$(curl -q -sS -m 25 -X "$1" -K <(printf 'header = "Authorization: Bearer %s"\n' "$KEY") \
    ${data[@]+"${data[@]}"} -w '\n%{http_code}' "$API$2" 2>/dev/null)
  STATUS=${out##*$'\n'}
  BODY=${out%$'\n'*}
}

problem() {
  case "$STATUS" in
    000 | "") echo "Could not reach SupaBird" ;;
    401) echo "SupaBird did not accept the API key" ;;
    402) echo "The SupaBird API needs a Pro or trial account" ;;
    429) echo "Too many requests. Try again in a minute" ;;
    *) echo "SupaBird error (HTTP $STATUS)" ;;
  esac
}

set_key() {
  local key
  key=$(js 'function run() { var a = app(); a.activate(); return a.displayDialog("Paste your SupaBird API key (Profile → API & Apps). It is saved in your macOS Keychain.", {withTitle: "SupaBird", defaultAnswer: "", hiddenAnswer: true, buttons: ["Cancel", "Save"], defaultButton: "Save", cancelButton: "Cancel"}).textReturned; }' 2>/dev/null) || return 0
  key=${key//[[:space:]]/}
  if ! [[ $key =~ ^[A-Za-z0-9_.-]+$ ]]; then
    say "That doesn't look like an API key. Nothing was saved."
    return 1
  fi
  # "security -i" reads the command from stdin, so the key stays out of the process list.
  printf 'add-generic-password -U -s %s -a supabird -w %s\n' "$SERVICE" "$key" | security -i >/dev/null 2>&1
  [ "$(read_key)" = "$key" ] || say "The key could not be saved to the Keychain."
}

# Runs only when the menu item is clicked: the clipboard is not read at any other time.
save_draft() {
  local text body
  KEY=$(read_key) || { say "Set your API key first."; return 1; }
  text=$(pbpaste)
  [[ $text =~ [^[:space:]] ]] || { say "The clipboard has no text."; return 1; }
  [ "${#text}" -le 25000 ] || { say "The clipboard text is over 25,000 characters."; return 1; }
  printf '%s' "$text" | js 'function run() { var t = stdin(), a = app(); a.activate(); a.displayDialog("Save the clipboard text as a SupaBird draft? Nothing is posted.\n\n" + (t.length > 300 ? t.slice(0, 300) + "…" : t), {withTitle: "SupaBird", buttons: ["Cancel", "Save draft"], defaultButton: "Save draft", cancelButton: "Cancel"}); }' >/dev/null 2>&1 || return 0
  body=$(printf '%s' "$text" | js 'function run() { return JSON.stringify({text: stdin()}); }')
  request POST /drafts < <(printf '%s' "$body")
  if [ "$STATUS" = 201 ]; then
    say "Saved to your SupaBird drafts."
  else
    local detail
    detail=$(printf '%s' "$BODY" | js 'function run() { try { return String(JSON.parse(stdin()).message || ""); } catch (e) { return ""; } }')
    say "The draft was not saved. $(problem). $detail"
    return 1
  fi
}

footer() {
  echo "---"
  if [ -n "$KEY" ]; then
    echo "Save clipboard as draft | shell=$SELF_PARAM param1=draft terminal=false"
  fi
  echo "Open SupaBird | href=$APP"
  echo "Set API key… | shell=$SELF_PARAM param1=set-key terminal=false refresh=true"
  echo "Refresh | refresh=true"
}

menu() {
  local extra=""
  KEY=$(read_key) || KEY=""
  if [ -z "$KEY" ]; then
    echo "setup | image=$ICON"
    echo "---"
    echo "Set your SupaBird API key to see scheduled posts"
    footer
    return
  fi
  request GET "/posts/scheduled?limit=100"
  if [ "$STATUS" = 200 ]; then
    # SwiftBar also turns ":name:" into symbols; xbar rejects the parameter that stops it.
    [ -n "$SWIFTBAR" ] && extra=" symbolize=false"
    printf '%s' "$BODY" | js "$JS_MENU" "$ICON" "$APP" "$extra"
  else
    echo "! | image=$ICON"
    echo "---"
    problem
  fi
  footer
}

case "${1:-}" in
  draft) save_draft ;;
  set-key) set_key ;;
  *) menu ;;
esac
