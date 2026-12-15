#!/usr/bin/env python3
# <xbar.title>battle.training standings</xbar.title>
# <xbar.version>v1.1</xbar.version>
# <xbar.author>1808092089 with Codex</xbar.author>
# <xbar.author.github>1808092089</xbar.author.github>
# <xbar.desc>Track a favorite bot's rank, score, and record on a selected ladder.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/1808092089/xbar-plugins/feature-battle-standings/.images/battle-standings.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://battle.training/ladder</xbar.abouturl>
# <xbar.var>string(VAR_FAVORITE=""): Favorite bot name, or leave blank for the leader.</xbar.var>
# <xbar.var>select(VAR_LADDER="public"): Ladder to follow. [public, air, space, silent-service, armor-preview]</xbar.var>

import json
import os
from dataclasses import dataclass
from datetime import datetime, timezone
from http.client import HTTPException, HTTPSConnection


MAX_BYTES = 2 * 1024 * 1024
LADDERS = {
    "public": "Public ladder",
    "air": "Air",
    "space": "Space",
    "silent-service": "Silent Service",
    "armor-preview": "Armor preview",
}


@dataclass(frozen=True)
class Entry:
    rank: int
    bot: str
    score: int
    wins: int
    losses: int
    draws: int


def fetch_ladder(path):
    connection = HTTPSConnection("api.battle.training", timeout=6)
    try:
        connection.request("GET", f"/api/{path}", headers={"Accept": "application/json"})
        response = connection.getresponse()
        if response.status != 200:
            raise HTTPException("ladder request unsuccessful")
        data = response.read(MAX_BYTES + 1)
        if len(data) > MAX_BYTES:
            raise ValueError("oversized ladder")
        return json.loads(data)
    finally:
        connection.close()


def parse_ladder(data, ladder):
    if not isinstance(data, dict):
        raise ValueError("missing ladder")
    if ladder == "public":
        rows = data.get("entries")
        timestamp = data.get("updated_at")
        if type(timestamp) is not int or not 0 <= timestamp <= 253402300799999:
            raise ValueError("invalid update time")
        updated = datetime.fromtimestamp(timestamp // 1000, timezone.utc)
    else:
        if data.get("slug") != ladder:
            raise ValueError("unexpected ladder")
        rows = data.get("standings")
        updated = None
    if not isinstance(rows, list):
        raise ValueError("missing standings")
    entries = []
    for item in rows:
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


def standings_menu(updated, entries, favorite, ladder):
    if favorite:
        selected = next((entry for entry in entries if entry.bot.casefold() == favorite.casefold()), None)
    else:
        selected = entries[0] if entries else None
    prefix = "BT" if ladder == "public" else f"BT {LADDERS[ladder]}"
    title = f"{prefix} #{selected.rank}" if selected else f"{prefix} —"
    lines = [title, "---"]
    if selected:
        label = "Following" if favorite else "Leader"
        lines.extend([
            f"{label} · {menu_text(selected.bot)} | emojize=false",
            f"Rank #{selected.rank} · {selected.score} points",
            f"{selected.wins} wins · {selected.losses} losses · {selected.draws} draws",
            "---",
        ])
    elif favorite:
        lines.append(f"Unranked in this feed · {menu_text(favorite)} | emojize=false")
    if entries:
        lines.append(LADDERS[ladder])
        for entry in entries[:5]:
            lines.append(f"#{entry.rank}  {menu_text(entry.bot)}  ·  {entry.score} pts | emojize=false")
    else:
        lines.append("No standings published")
    if updated is None:
        lines.append(f"Fetched {datetime.now(timezone.utc):%Y-%m-%d %H:%M} UTC")
    else:
        lines.append(f"Feed updated {updated:%Y-%m-%d %H:%M} UTC")
    return lines


def main():
    ladder = os.environ.get("VAR_LADDER", "").strip().lower() or "public"
    if ladder not in LADDERS:
        print("BT settings\n---\nChoose a supported ladder in the plugin settings.\nRefresh | refresh=true")
        return
    path = "ladder" if ladder == "public" else f"ladders/{ladder}"
    label = "public ladder" if ladder == "public" else f"{LADDERS[ladder]} ladder"
    try:
        updated, entries = parse_ladder(fetch_ladder(path), ladder)
        lines = standings_menu(updated, entries, os.environ.get("VAR_FAVORITE", "").strip(), ladder)
    except (OSError, HTTPException):
        lines = ["BT offline", "---", f"Could not reach the {label}."]
    except (ValueError, RecursionError):
        lines = ["BT unavailable", "---", f"The {label} returned an unreadable response."]
    lines.extend(["---", f"Open {label} | href=https://battle.training/{path}", "Refresh | refresh=true"])
    print("\n".join(lines))


if __name__ == "__main__":
    main()
