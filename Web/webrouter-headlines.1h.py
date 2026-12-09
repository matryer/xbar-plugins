#!/usr/bin/env -S -P${HOME}/.local/bin:/opt/homebrew/bin:/usr/local/bin:/usr/bin uv run --quiet --script
# -*- coding: utf-8 -*-
# /// script
# requires-python = ">=3.11"
# dependencies = ["webrouter>=0.17"]
# ///

# <xbar.title>WebRouter Headlines</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Yogev Heskia</xbar.author>
# <xbar.author.github>yogev-nimble</xbar.author.github>
# <xbar.desc>Latest web results for the topics you follow, grouped by topic. Uses WebRouter's keyless search: no account or API key needed.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/matryer/xbar-plugins/main/.images/webrouter-headlines.png</xbar.image>
# <xbar.dependencies>uv,python3,webrouter</xbar.dependencies>
# <xbar.abouturl>https://github.com/Nimbleway/webrouter</xbar.abouturl>
# <xbar.var>string(VAR_TOPICS="open source AI, macOS"): Comma-separated topics to follow.</xbar.var>
# <xbar.var>number(VAR_RESULTS=5): Results per topic (1-10).</xbar.var>
# <xbar.var>select(VAR_RECENCY="week"): How recent the results should be. [day, week, month, year]</xbar.var>
# <xbar.var>boolean(VAR_NEWS=true): Add "news" to each topic so results favour fresh articles over reference pages.</xbar.var>
# <xbar.var>boolean(VAR_SHOW_HEADLINE=true): Show the top headline in the menu bar instead of a count.</xbar.var>

# Setup: install uv (https://docs.astral.sh/uv/), e.g. `brew install uv`.
# On first run uv fetches Python 3.11+ and WebRouter into its own cache.
# The plugin ignores provider keys in your environment and always uses
# WebRouter's keyless search, so nothing is billed.

import os
import sys
from urllib.parse import urlparse

ICON = "📰"
RECENCIES = ("day", "week", "month", "year")


def clean(text):
    # "|" separates xbar parameters and a leading "-" starts a submenu.
    text = " ".join(str(text or "").split()).replace("|", "¦")
    return text.lstrip("-").strip() or "(untitled)"


def settings():
    topics = [t.strip() for t in os.environ.get("VAR_TOPICS", "open source AI, macOS").split(",")]
    topics = [t for t in topics if t] or ["open source AI"]
    try:
        results = int(os.environ.get("VAR_RESULTS", "5"))
    except ValueError:
        results = 5
    recency = os.environ.get("VAR_RECENCY", "week").strip().lower()
    if recency not in RECENCIES:
        recency = "week"
    news = flag("VAR_NEWS")
    show_headline = flag("VAR_SHOW_HEADLINE")
    return topics, max(1, min(results, 10)), recency, news, show_headline


def flag(name):
    return os.environ.get(name, "true").strip().lower() != "false"


def fetch(topics, results, recency, news):
    from web_router import WebRouter

    # use_environment=False: keyless backends only, never keys from the shell.
    router = WebRouter(use_environment=False)
    sections = []
    for topic in topics:
        try:
            query = f"{topic} news" if news and "news" not in topic.lower() else topic
            response = router.search(query, max_results=results, recency=recency, timeout=30)
            sections.append((topic, response.results[:results], None))
        except Exception as error:  # one failing topic should not hide the others
            sections.append((topic, [], str(error) or type(error).__name__))
    return sections


def render(sections, recency, show_headline):
    first = next((r for _, items, _ in sections for r in items), None)
    total = sum(len(items) for _, items, _ in sections)
    if first is None:
        print(f"{ICON} ! | color=red")
    elif show_headline:
        print(f"{ICON} {clean(first.title)} | length=40 href={first.url}")
    else:
        print(f"{ICON} {total}")
    print("---")
    for topic, items, error in sections:
        print(f"{clean(topic)} · past {recency} | size=12 color=gray")
        if error:
            print(f"Search failed: {clean(error)} | length=60 color=red")
        elif not items:
            print("No results | disabled=true")
        for item in items:
            source = urlparse(item.url).netloc.removeprefix("www.")
            print(f"{clean(item.title)} | href={item.url} length=70")
            print(f"--Open on {source} | href={item.url}")
            if item.published_date:
                print(f"--Published {clean(item.published_date)[:10]} | disabled=true")
        print("---")
    print("Refresh | refresh=true")
    print("About WebRouter | href=https://github.com/Nimbleway/webrouter")


def main():
    topics, results, recency, news, show_headline = settings()
    try:
        sections = fetch(topics, results, recency, news)
    except ImportError:
        print(f"{ICON} ! | color=red")
        print("---")
        print("WebRouter is not installed for this Python | color=red")
        print("Install uv, then refresh | href=https://docs.astral.sh/uv/")
        print("Refresh | refresh=true")
        return 0
    render(sections, recency, show_headline)
    return 0


if __name__ == "__main__":
    sys.exit(main())
