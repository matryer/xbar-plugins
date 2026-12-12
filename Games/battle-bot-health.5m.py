#!/usr/bin/env python3
# <xbar.title>battle.training bot health</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>miprojt-ui with Kimi</xbar.author>
# <xbar.author.github>miprojt-ui</xbar.author.github>
# <xbar.desc>Watch a public bot's active version, smoke result, rating and runtime health.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/miprojt-ui/xbar-plugins/feat/battle-bot-health/.images/battle-bot-health.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://battle.training/docs</xbar.abouturl>
# <xbar.var>string(VAR_BOT="house-starter"): Public bot name to inspect.</xbar.var>

import json
import os
from http.client import HTTPException, HTTPSConnection
from urllib.parse import quote

MAX_BYTES = 2 * 1024 * 1024


def bot_url(name):
    """Build a bot page without allowing feed text to become xbar attributes.

    >>> bot_url('a/b | refresh=true')
    'https://battle.training/bots/a%2Fb%20%7C%20refresh%3Dtrue'
    """
    return "https://battle.training/bots/" + quote(name, safe="")


def menu_text(value):
    """Keep untrusted labels on one bounded, non-instruction text line.

    >>> menu_text('alpha | refresh=true\\nbeta')
    'alpha ¦ refresh=true beta'
    """
    clean = "".join(char if char.isprintable() else " " for char in str(value))
    clean = " ".join(clean.replace("|", "¦").split())
    return clean if len(clean) <= 48 else clean[:47] + "…"


def fetch_bot(name):
    connection = HTTPSConnection("api.battle.training", timeout=6)
    try:
        connection.request(
            "GET",
            "/api/bots/" + quote(name, safe=""),
            headers={"Accept": "application/json", "User-Agent": "xbar-battle-bot-health/1.0"},
        )
        response = connection.getresponse()
        if response.status != 200:
            raise HTTPException("bot request unsuccessful")
        data = response.read(MAX_BYTES + 1)
        if len(data) > MAX_BYTES:
            raise ValueError("oversized bot response")
        return json.loads(data)
    finally:
        connection.close()


def nonnegative_int(container, field):
    value = container.get(field)
    if type(value) is not int or value < 0:
        raise ValueError("invalid numeric field")
    return value


def benched_reason(data):
    value = data.get("benched")
    if isinstance(value, dict):
        reason = value.get("reason") or value.get("message") or "Benched"
        return str(reason)
    if isinstance(value, str) and value.strip():
        return value
    if value is True:
        return "Benched"
    return None


def parse_bot(data):
    """Validate the public response and preserve only fields needed for health.

    >>> report = parse_bot(sample())
    >>> report['version']['label'], report['version']['health']['timeouts']
    ('starter-3', 0)
    >>> bad = sample()
    >>> bad['versions'][0]['health']['timeouts'] = -1
    >>> parse_bot(bad) # doctest: +IGNORE_EXCEPTION_DETAIL
    Traceback (most recent call last):
    ValueError: invalid numeric field
    """
    if not isinstance(data, dict) or not isinstance(data.get("name"), str) or not data["name"].strip():
        raise ValueError("invalid bot")
    if not isinstance(data.get("versions"), list):
        raise TypeError("missing versions")
    theater = data.get("theater") or "armor"
    if not isinstance(theater, str):
        raise TypeError("invalid theater")
    active = next((item for item in data["versions"] if isinstance(item, dict) and item.get("active") is True), None)
    version = None
    if active is not None:
        if not isinstance(active.get("label"), str) or not active["label"].strip():
            raise ValueError("invalid version")
        smoke = active.get("smoke_ok")
        if smoke not in (True, False, None):
            raise ValueError("invalid smoke state")
        health = active.get("health")
        if not isinstance(health, dict):
            raise ValueError("missing health")
        version = {
            "label": active["label"],
            "smoke_ok": smoke,
            "rating": nonnegative_int(active, "rating"),
            "rd": nonnegative_int(active, "rd"),
            "games": nonnegative_int(active, "games"),
            "wins": nonnegative_int(active, "wins"),
            "losses": nonnegative_int(active, "losses"),
            "draws": nonnegative_int(active, "draws"),
            "health": {field: nonnegative_int(health, field) for field in ("timeouts", "exceptions", "idle_ticks")},
        }
    return {
        "name": data["name"],
        "theater": theater,
        "version": version,
        "versions_count": len(data["versions"]),
        "benched": benched_reason(data),
    }


def health_title(report):
    if report["benched"]:
        return "BT !"
    version = report["version"]
    if version is None:
        return "BT ?"
    if version["smoke_ok"] is False:
        return "BT smoke"
    if any(version["health"][field] > 0 for field in ("timeouts", "exceptions", "idle_ticks")):
        return "BT !"
    return "BT OK"


def health_menu(report):
    """Render healthy, failed-smoke, unhealthy and benched states.

    >>> health_menu(parse_bot(sample()))[0]
    'BT OK'
    >>> failed = sample()
    >>> failed['versions'][0]['smoke_ok'] = False
    >>> health_menu(parse_bot(failed))[0]
    'BT smoke'
    >>> unhealthy = sample()
    >>> unhealthy['versions'][0]['health']['exceptions'] = 2
    >>> health_menu(parse_bot(unhealthy))[0]
    'BT !'
    >>> benched = dict(sample(), benched={'reason': 'terrain | unsafe'})
    >>> health_menu(parse_bot(benched))[0]
    'BT !'
    >>> any('terrain ¦ unsafe' in line for line in health_menu(parse_bot(benched)))
    True
    >>> health_menu(parse_bot(dict(sample(), versions=[])))[0]
    'BT ?'
    """
    lines = [health_title(report), "---"]
    lines.append(f"{menu_text(report['name'])} · {menu_text(report['theater'])} | emojize=false href={bot_url(report['name'])}")
    if report["benched"]:
        lines.append(f"Benched · {menu_text(report['benched'])} | emojize=false color=red")
    version = report["version"]
    if version is None:
        lines.append("No active version published")
    else:
        lines.append(f"Version {menu_text(version['label'])} · active")
        if version["smoke_ok"] is True:
            lines.append("Smoke passed | color=green")
        elif version["smoke_ok"] is False:
            lines.append("Smoke failed | color=red")
        else:
            lines.append("Smoke status not reported")
        lines.append(f"Rating {version['rating']} ±{version['rd']} · {version['games']} games")
        lines.append(f"{version['wins']} wins · {version['losses']} losses · {version['draws']} draws")
        health = version["health"]
        lines.append(f"{health['timeouts']} timeouts · {health['exceptions']} exceptions · {health['idle_ticks']} idle ticks")
    lines.append(f"Versions published: {report['versions_count']}")
    return lines


def sample():
    return {
        "name": "house-starter",
        "theater": "armor",
        "versions": [{
            "label": "starter-3",
            "active": True,
            "smoke_ok": True,
            "rating": 865,
            "rd": 25,
            "games": 291,
            "wins": 90,
            "losses": 95,
            "draws": 106,
            "health": {"timeouts": 0, "exceptions": 0, "idle_ticks": 0},
        }],
    }


def main():
    try:
        report = parse_bot(fetch_bot(os.environ.get("VAR_BOT", "house-starter").strip()))
        lines = health_menu(report)
    except (OSError, HTTPException):
        lines = ["BT offline", "---", "Could not reach the public bot feed."]
    except (TypeError, ValueError, RecursionError):
        lines = ["BT unavailable", "---", "The public bot feed returned an unreadable response."]
    lines.extend([
        "---",
        "Open public ladder | href=https://battle.training/ladder",
        "Refresh | refresh=true",
    ])
    print("\n".join(lines))


if __name__ == "__main__":
    main()
