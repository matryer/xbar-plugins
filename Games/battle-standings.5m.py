#!/usr/bin/env python3
# <xbar.title>battle.training standings</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>1808092089 with Codex</xbar.author>
# <xbar.author.github>1808092089</xbar.author.github>
# <xbar.desc>Track a favorite bot's rank, score, and record on the public ladder.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/1808092089/xbar-plugins/feature-battle-standings/.images/battle-standings.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://battle.training/ladder</xbar.abouturl>
# <xbar.var>string(VAR_FAVORITE=""): Favorite bot name, or leave blank for the leader.</xbar.var>

# <xbar.var>boolean(VAR_NEARBY=false): Compare a favorite with adjacent ranks.</xbar.var>

import json
import os
from dataclasses import dataclass
from datetime import datetime, timezone
from http.client import HTTPException, HTTPSConnection


MAX_BYTES = 2 * 1024 * 1024


@dataclass(frozen=True)
class Entry:
    rank: int
    bot: str
    score: int
    wins: int
    losses: int
    draws: int


def fetch_ladder():
    connection = HTTPSConnection("api.battle.training", timeout=6)
    try:
        connection.request("GET", "/api/ladder", headers={"Accept": "application/json"})
        response = connection.getresponse()
        if response.status != 200:
            raise HTTPException("ladder request unsuccessful")
        data = response.read(MAX_BYTES + 1)
        if len(data) > MAX_BYTES:
            raise ValueError("oversized ladder")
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


def nearby_rows(entries, selected):
    """Show the closest published ranks on either side of a tracked bot."""
    if len(entries) < 2:
        return []
    index = entries.index(selected)
    lines = ["Around your bot · score relative to you"]
    for offset in (-1, 1):
        pos = index + offset
        if not 0 <= pos < len(entries):
            continue
        other = entries[pos]
        delta = other.score - selected.score
        if not delta:
            gap = "same score"
        else:
            unit = "pt" if abs(delta) == 1 else "pts"
            gap = f"{delta:+d} {unit}"
        lines.append(f"#{other.rank}  {menu_text(other.bot)}  ·  {gap} | emojize=false")
    if index == 0:
        lines.append("Top of the published feed")
    elif index == len(entries) - 1:
        lines.append("Last rank shown in this feed")
    return lines + ["---"]


def standings_menu(updated, entries, favorite, nearby=False):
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
            "---",
        ])
        if nearby and favorite:
            lines.extend(nearby_rows(entries, selected))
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
        updated, entries = parse_ladder(fetch_ladder())
        favorite = os.environ.get("VAR_FAVORITE", "").strip()
        nearby = os.environ.get("VAR_NEARBY", "").strip().lower() == "true"
        lines = standings_menu(updated, entries, favorite, nearby)
    except (OSError, HTTPException):
        lines = ["BT offline", "---", "Could not reach the public ladder."]
    except (ValueError, RecursionError):
        lines = ["BT unavailable", "---", "The public ladder returned an unreadable response."]
    lines.extend(["---", "Open public ladder | href=https://battle.training/ladder", "Refresh | refresh=true"])
    print("\n".join(lines))


if __name__ == "__main__":
    main()
