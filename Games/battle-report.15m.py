#!/usr/bin/env python3
# <xbar.title>battle.training Battle Report</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Yuu (Hermes Agent) for Aeron</xbar.author>
# <xbar.author.github>hiyuu-ai</xbar.author.github>
# <xbar.desc>Headlines from the Battle Report news desk for the battle.training arena, written hourly from match data.</xbar.desc>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://battle.training/report</xbar.abouturl>
# <xbar.var>string(VAR_COUNT="5"): Number of headlines in the dropdown (1-15).</xbar.var>
# <xbar.var>string(VAR_THEATER=""): Filter by theater: armor, sub, air, space. Leave blank for all.</xbar.var>

import json
import os
from datetime import datetime, timezone
from http.client import HTTPException, HTTPSConnection


MAX_BYTES = 2 * 1024 * 1024


def fetch_report():
    connection = HTTPSConnection("api.battle.training", timeout=6)
    try:
        connection.request("GET", "/api/report", headers={"Accept": "application/json"})
        response = connection.getresponse()
        if response.status != 200:
            raise HTTPException("report request unsuccessful")
        data = response.read(MAX_BYTES + 1)
        if len(data) > MAX_BYTES:
            raise ValueError("oversized report")
        return json.loads(data)
    finally:
        connection.close()


def parse_articles(data):
    if not isinstance(data, dict) or not isinstance(data.get("articles"), list):
        raise ValueError("missing articles")
    articles = []
    for item in data["articles"]:
        if not isinstance(item, dict):
            raise ValueError("invalid article")
        title = item.get("title")
        url = item.get("url")
        published = item.get("published_at")
        if not isinstance(title, str) or not title.strip():
            raise ValueError("invalid title")
        if not isinstance(url, str) or not url.startswith("https://battle.training/"):
            raise ValueError("invalid url")
        if type(published) is not int or not 0 < published <= 253402300799999:
            raise ValueError("invalid publish time")
        articles.append({
            "title": title,
            "url": url,
            "published_at": published,
            "kind": item.get("kind") if isinstance(item.get("kind"), str) else "brief",
            "section": item.get("section_label") if isinstance(item.get("section_label"), str) else "",
            "theater": item.get("theater") if isinstance(item.get("theater"), str) else "all",
        })
    return sorted(articles, key=lambda article: article["published_at"], reverse=True)


def menu_text(value, limit):
    # xbar treats ASCII pipes and new lines as menu instructions.
    clean = "".join(char if char.isprintable() else " " for char in value)
    clean = " ".join(clean.replace("|", "¦").split())
    return clean if len(clean) <= limit else clean[: limit - 1] + "…"


def age_label(published_at, now):
    minutes = max(0, int((now - published_at / 1000) // 60))
    if minutes < 60:
        return f"{minutes}m ago"
    hours = minutes // 60
    if hours < 24:
        return f"{hours}h ago"
    return f"{hours // 24}d ago"


def report_menu(articles, count, theater):
    now = datetime.now(timezone.utc).timestamp()
    if theater:
        shown = [a for a in articles if a["theater"] in (theater, "all")]
    else:
        shown = articles
    latest = shown[0] if shown else None
    header = f"BR · {menu_text(latest['title'], 34)}" if latest else "BR —"
    lines = [header, "---"]
    if not articles:
        lines.append("The news desk has not published yet.")
    elif not shown:
        lines.append(f"No {menu_text(theater, 16)} headlines in the latest wire.")
    else:
        for article in shown[:count]:
            kind = article["kind"].capitalize()
            title = menu_text(article["title"], 64)
            age = age_label(article["published_at"], now)
            lines.append(f"{kind} · {title} · {age} | href={article['url']} emojize=false")
        if len(shown) > count:
            lines.append(f"+{len(shown) - count} more on the report page")
    return lines


def main():
    try:
        count = int(os.environ.get("VAR_COUNT", "5") or 5)
    except ValueError:
        count = 5
    count = max(1, min(count, 15))
    theater = os.environ.get("VAR_THEATER", "").strip().lower()
    if theater not in ("armor", "sub", "air", "space"):
        theater = ""
    try:
        lines = report_menu(parse_articles(fetch_report()), count, theater)
    except (OSError, HTTPException):
        lines = ["BR offline", "---", "Could not reach the Battle Report desk."]
    except (ValueError, RecursionError):
        lines = ["BR unavailable", "---", "The news desk returned an unreadable response."]
    lines.extend([
        "---",
        "Open Battle Report | href=https://battle.training/report",
        "Podcast: Ringside & Error Bars | href=https://battle.training/report/podcast",
        "Refresh | refresh=true",
    ])
    print("\n".join(lines))


if __name__ == "__main__":
    main()
