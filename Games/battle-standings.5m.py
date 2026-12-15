#!/usr/bin/env python3
# <xbar.title>battle.training standings</xbar.title>
# <xbar.version>v1.1</xbar.version>
# <xbar.author>1808092089 with Codex</xbar.author>
# <xbar.author.github>1808092089</xbar.author.github>
# <xbar.desc>Track a favorite bot's rank, score, and record on the public ladder.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/1808092089/xbar-plugins/feature-battle-standings/.images/battle-standings.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://battle.training/ladder</xbar.abouturl>
# <xbar.var>string(VAR_FAVORITE=""): Favorite bot name, or leave blank for the leader.</xbar.var>
# <xbar.var>boolean(VAR_NEARBY=false): Compare a favorite with adjacent ranks.</xbar.var>
# <xbar.var>string(VAR_RIVAL=""): Compare a second bot with your favorite.</xbar.var>
# <xbar.var>boolean(VAR_FORM=false): Show recent public sets (one extra request).</xbar.var>

import json
import os
from dataclasses import dataclass
from datetime import datetime, timezone
from http.client import HTTPException, HTTPSConnection
from typing import Optional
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
    rank_delta: Optional[int] = None


def fetch_json(path, timeout=6):
    connection = HTTPSConnection("api.battle.training", timeout=timeout)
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
            item.get("rank_delta") if type(item.get("rank_delta")) is int else None,
        ))
    return updated, sorted(entries, key=lambda entry: entry.rank)


def menu_text(value):
    # xbar treats ASCII pipes and new lines as menu instructions. Every
    # variable label below also starts with a fixed prefix or numeric rank.
    clean = "".join(char if char.isprintable() else " " for char in value)
    clean = " ".join(clean.replace("|", "¦").split())
    return clean if len(clean) <= 48 else clean[:47] + "…"


def win_rate(entry):
    total = entry.wins + entry.losses + entry.draws
    return f"{entry.wins / total:.1%} wins" if total else "no games"


def recent_form(bot):
    """Summarize completed public sets, across versions, oldest first."""
    path = "/api/matches?" + urlencode({"bot": bot, "limit": 20})
    try:
        data = fetch_json(path, timeout=3)
        if not isinstance(data, dict) or not isinstance(data.get("matches"), list):
            raise ValueError("missing matches")
    except (OSError, HTTPException, ValueError, RecursionError):
        return "Recent sets unavailable"
    results = {}
    for match in data["matches"]:
        if not isinstance(match, dict) or match.get("status") != "done" or match.get("ladder") != "public":
            continue
        mid, end = match.get("id"), match.get("finished_at")
        if not isinstance(mid, str) or not mid or type(end) is not int or "winner" not in match:
            continue
        sides = [match.get("a"), match.get("b")]
        if not all(isinstance(side, dict) and isinstance(side.get("bot"), str) for side in sides):
            continue
        names = [side["bot"] for side in sides]
        winner = match["winner"]
        if names.count(bot) != 1:
            continue
        if winner is None:
            result = "D"
        elif type(winner) is int and winner in (0, 1):
            result = "W" if names[winner] == bot else "L"
        else:
            continue
        results[mid] = (end, result)
    if not results:
        return "No usable public sets in the last 20 results"
    newest = sorted(results.values(), key=lambda pair: pair[0], reverse=True)[:10]
    form = "".join(result for _, result in reversed(newest))
    return f"Public sets · {form} · latest → · {form.count('W')}/{len(form)} wins"


def comparison(other, selected):
    gap = other.score - selected.score
    delta = f"{gap:+d} {'pt' if abs(gap) == 1 else 'pts'}" if gap else "same score"
    return f"#{other.rank}  {menu_text(other.bot)}  ·  {delta} · {win_rate(other)} | emojize=false"


def nearby_rows(entries, selected):
    """Show the closest published ranks on either side of a tracked bot."""
    if len(entries) < 2:
        return []
    index = entries.index(selected)
    lines = ["Around your bot · score relative to you"]
    if index:
        above = entries[index - 1]
        lines.append(comparison(above, selected))
        if above.score >= selected.score:
            target = above.score + 1
            lines.append(f"Score to pass #{above.rank} · {target} (+{target - selected.score})")
    if index + 1 < len(entries):
        lines.append(comparison(entries[index + 1], selected))
    if index == 0:
        lines.append("Top of the published feed")
    elif index == len(entries) - 1:
        lines.append("Last rank shown in this feed")
    return lines + ["---"]


def standings_menu(updated, entries, favorite, nearby=False, rival="", form=False):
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
        if favorite and (nearby or rival or form):
            movement = selected.rank_delta
            detail = win_rate(selected)
            if movement is not None:
                change = f"{'↑' if movement > 0 else '↓'}{abs(movement)}" if movement else "unchanged"
                detail += f" · rank {change}"
            lines.insert(-1, detail)
            if form:
                lines.insert(-1, recent_form(selected.bot))
        if nearby and favorite:
            lines.extend(nearby_rows(entries, selected))
        if favorite and rival and rival.casefold() != selected.bot.casefold():
            other = next((e for e in entries if e.bot.casefold() == rival.casefold()), None)
            lines.append("Rival · score relative to you")
            lines.append(comparison(other, selected) if other else
                         f"Not in feed · {menu_text(rival)} | emojize=false")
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
        favorite = os.environ.get("VAR_FAVORITE", "").strip()
        nearby = os.environ.get("VAR_NEARBY", "").strip().lower() == "true"
        rival = os.environ.get("VAR_RIVAL", "").strip()
        form = os.environ.get("VAR_FORM", "").strip().lower() == "true"
        lines = standings_menu(updated, entries, favorite, nearby, rival, form)
    except (OSError, HTTPException):
        lines = ["BT offline", "---", "Could not reach the public ladder."]
    except (ValueError, RecursionError, OverflowError):
        lines = ["BT unavailable", "---", "The public ladder returned an unreadable response."]
    lines.extend(["---", "Open public ladder | href=https://battle.training/ladder", "Refresh | refresh=true"])
    print("\n".join(lines))


if __name__ == "__main__":
    main()
