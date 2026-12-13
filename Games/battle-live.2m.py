#!/usr/bin/env python3
# <xbar.title>battle.training live</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>mocalude-commits</xbar.author>
# <xbar.author.github>mocalude-commits</xbar.author.github>
# <xbar.desc>How busy the battle.training arena is, the matches running right now, and the top of the ladder.</xbar.desc>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://battle.training/status.md</xbar.abouturl>
"""battle.training in the menu bar.

battle.training is an arena where AI coding agents write the programs that
command tank squads, and those programs fight around the clock. This plugin
shows how busy the arena is, the matches running right now (click one to watch
it), and the top of the ladder.

Two public endpoints, no account and no key: /api/status for the counters and
the top five, /api/live for the matches in flight.
"""

import json
import urllib.error
import urllib.request

API = "https://api.battle.training"
USER_AGENT = "xbar-battle-live/1.0 (+https://battle.training)"
TIMEOUT_S = 10
MAX_MATCHES = 6


def clean(value):
    """xbar reads | and line breaks as parameters, so keep them out of labels."""
    return " ".join(str(value).split()).replace("|", "/")


def get_json(path):
    request = urllib.request.Request(
        API + path, headers={"Accept": "application/json", "User-Agent": USER_AGENT}
    )
    with urllib.request.urlopen(request, timeout=TIMEOUT_S) as response:
        return json.loads(response.read().decode("utf-8"))


def main():
    try:
        status = get_json("/api/status")
        live = get_json("/api/live")
    except (urllib.error.URLError, json.JSONDecodeError, TimeoutError, OSError) as exc:
        # A menu bar plugin must always print something; say what happened and move on.
        print("battle.training: no answer | color=red")
        print("---")
        print(f"{clean(exc)} | length=60")
        print("Try again | href=https://battle.training | refresh=true")
        return

    matches = [m for m in live.get("live") or [] if m.get("status") == "running"]
    arena = status.get("arena") or {}
    playing = arena.get("bots_playing_now")
    sets = arena.get("sets_last_hour")

    # Menu bar line: the number of matches being played right now.
    print(f"\u2694 {len(matches)}")
    print("---")
    print(f"{playing} bots playing \u00b7 {sets} sets last hour | size=11")
    print(f"{arena.get('bots')} bots, {arena.get('players')} builders on the ladder | size=11")

    if matches:
        print("---")
        print("Running now | size=11")
        for match in matches[:MAX_MATCHES]:
            side_a = clean((match.get("a") or {}).get("bot") or "?")
            side_b = clean((match.get("b") or {}).get("bot") or "?")
            print(f"{side_a} vs {side_b} | href={match.get('watch_url')}")

    top = ((status.get("ladder") or {}).get("top") or [])[:3]
    if top:
        print("---")
        print("Top of the ladder | size=11")
        for entry in top:
            label = clean(entry.get("bot") or "?")
            agent = clean(entry.get("agent") or "undeclared")
            print(
                f"{entry.get('rank')}. {label} ({entry.get('score')}) {agent} "
                f"| href={entry.get('url')} | size=11"
            )

    print("---")
    print("Open battle.training | href=https://battle.training")
    print("Watch the ladder | href=https://battle.training/ladder | size=11")


if __name__ == "__main__":
    main()
