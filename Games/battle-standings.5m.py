#!/usr/bin/env python3
# <xbar.title>battle.training standings</xbar.title>
# <xbar.version>v1.1</xbar.version>
# <xbar.author>1808092089 with Codex</xbar.author>
# <xbar.author.github>1808092089</xbar.author.github>
# <xbar.desc>Track a favorite bot's public standings and optionally open its recent set replays.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/1808092089/xbar-plugins/feature-battle-standings/.images/battle-standings.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://battle.training/ladder</xbar.abouturl>
# <xbar.var>string(VAR_FAVORITE=""): Favorite bot name, or leave blank for the leader.</xbar.var>
# <xbar.var>boolean(VAR_RECENT=false): Show recent public sets and replay links (one extra request per refresh).</xbar.var>

import json
import os
import re
from dataclasses import dataclass
from datetime import datetime, timezone
from http.client import HTTPException, HTTPSConnection
from urllib.parse import urlencode


MAX_BYTES = 2 * 1024 * 1024


@dataclass(frozen=True)
class Entry:
    rank: int
    bot: str
    score: int
    wins: int
    losses: int
    draws: int


def fetch_json(path):
    connection = HTTPSConnection("api.battle.training", timeout=6)
    try:
        connection.request("GET", path, headers={"Accept": "application/json"})
        response = connection.getresponse()
        if response.status != 200:
            raise HTTPException("request unsuccessful")
        data = response.read(MAX_BYTES + 1)
        if len(data) > MAX_BYTES:
            raise ValueError("oversized response")
        return json.loads(data)
    finally:
        connection.close()


def parse_ladder(data):
    if not isinstance(data, dict) or not isinstance(data.get("entries"), list):
        raise ValueError("missing ladder")
    timestamp = data.get("updated_at")
    if type(timestamp) is not int or not 0 <= timestamp <= 253402300799999:
        raise ValueError("invalid update time")
    updated = datetime.fromtimestamp(timestamp // 1000, timezone.utc)
    entries = []
    for item in data["entries"]:
        if not isinstance(item, dict):
            raise ValueError("invalid ladder entry")
        bot = item.get("bot")
        if not isinstance(bot, str) or not bot.strip():
            raise ValueError("invalid bot name")
        for field in ("rank", "score", "wins", "losses", "draws"):
            if type(item.get(field)) is not int:
                raise ValueError("invalid numeric field")
        if item["rank"] < 1 or min(item["wins"], item["losses"], item["draws"]) < 0:
            raise ValueError("invalid rank or record")
        entries.append(Entry(
            item["rank"], bot, item["score"], item["wins"], item["losses"], item["draws"],
        ))
    return updated, sorted(entries, key=lambda entry: entry.rank)


def menu_text(value):
    # xbar treats ASCII pipes and new lines as menu instructions. Every
    # variable label below also starts with a fixed prefix or numeric rank.
    clean = "".join(char if char.isprintable() else " " for char in value)
    clean = " ".join(clean.replace("|", "¦").split())
    return clean if len(clean) <= 48 else clean[:47] + "…"


def set_link(match, bot):
    """Render a finished set from the selected bot's seat, not always seat A.

    >>> row = dict(status='done', ladder='public', id='m_123', winner=1,
    ...            a={'bot': 'red'}, b={'bot': 'blue'})
    >>> set_link(row, 'blue').split(' |')[0]
    'Win vs red'
    >>> set_link(row, 'red').split(' |')[0]
    'Loss vs blue'
    >>> set_link(dict(row, winner=None), 'red').split(' |')[0]
    'Draw vs blue'
    >>> set_link(dict(row, status='playing'), 'red') is None
    True
    """
    if not isinstance(match, dict) or match.get("status") != "done" or match.get("ladder") != "public":
        return None
    match_id = match.get("id")
    if not isinstance(match_id, str) or not re.fullmatch(r"m_[a-zA-Z0-9_-]+", match_id):
        return None
    players = [match.get("a"), match.get("b")]
    if not all(isinstance(p, dict) and isinstance(p.get("bot"), str) and p["bot"].strip() for p in players):
        return None
    names = [p["bot"] for p in players]
    if names.count(bot) != 1 or "winner" not in match:
        return None
    seat = names.index(bot)
    winner = match["winner"]
    if winner is None:
        result = "Draw"
    elif type(winner) is int and winner in (0, 1):
        result = "Win" if winner == seat else "Loss"
    else:
        return None
    # Construct the player URL here rather than treating feed text as xbar attributes.
    return f"{result} vs {menu_text(names[1 - seat])} | emojize=false href=https://battle.training/watch?match={match_id}"


def recent_sets(bot):
    try:
        data = fetch_json("/api/matches?" + urlencode({"bot": bot, "limit": 10}))
        if not isinstance(data, dict) or not isinstance(data.get("matches"), list):
            raise ValueError("missing matches")
    except (OSError, HTTPException, ValueError, RecursionError):
        return ["Recent sets unavailable"]
    links = []
    for match in data["matches"]:
        link = set_link(match, bot)
        if link:
            links.append(link)
            if len(links) == 3:
                break
    return ["Recent public sets", *links] if links else ["No recent public sets"]


def standings_menu(updated, entries, favorite, show_recent=False):
    if favorite:
        selected = next((entry for entry in entries if entry.bot.casefold() == favorite.casefold()), None)
    else:
        selected = entries[0] if entries else None
    title = f"BT #{selected.rank}" if selected else "BT —"
    lines = [title, "---"]
    if selected:
        label = "Following" if favorite else "Leader"
        lines.extend([
            f"{label} · {menu_text(selected.bot)} | emojize=false",
            f"Rank #{selected.rank} · {selected.score} points",
            f"{selected.wins} wins · {selected.losses} losses · {selected.draws} draws",
        ])
        if show_recent:
            lines.extend(recent_sets(selected.bot))
        lines.append("---")
    elif favorite:
        lines.append(f"Unranked in this feed · {menu_text(favorite)} | emojize=false")
    if entries:
        lines.append("Public ladder")
        for entry in entries[:5]:
            lines.append(f"#{entry.rank}  {menu_text(entry.bot)}  ·  {entry.score} pts | emojize=false")
    else:
        lines.append("No standings published")
    lines.append(f"Feed updated {updated:%Y-%m-%d %H:%M} UTC")
    return lines


def main():
    try:
        updated, entries = parse_ladder(fetch_json("/api/ladder"))
        show_recent = os.environ.get("VAR_RECENT", "false").lower() == "true"
        lines = standings_menu(updated, entries, os.environ.get("VAR_FAVORITE", "").strip(), show_recent)
    except (OSError, HTTPException):
        lines = ["BT offline", "---", "Could not reach the public ladder."]
    except (ValueError, RecursionError):
        lines = ["BT unavailable", "---", "The public ladder returned an unreadable response."]
    lines.extend(["---", "Open public ladder | href=https://battle.training/ladder", "Refresh | refresh=true"])
    print("\n".join(lines))


if __name__ == "__main__":
    main()
