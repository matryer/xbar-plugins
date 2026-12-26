#!/usr/bin/env python3
# <xbar.title>Job openings</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Ahmed Hasswa</xbar.author>
# <xbar.author.github>codeser</xbar.author.github>
# <xbar.desc>See who's hiring for a role and open the original posting. Start with a free daily US sample from The Jobs API.</xbar.desc>
# <xbar.image>https://thejobsapi.com/icon-512.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://thejobsapi.com/</xbar.abouturl>
# <xbar.var>string(VAR_TITLE=""): Job title, for example nurse. Leave blank for any role.</xbar.var>
# <xbar.var>select(VAR_MODE="Sample"): Sample is free. Account searches use plan credits on every refresh. [Sample, Account]</xbar.var>
# <xbar.var>select(VAR_COUNTRY="US"): Country for account searches. [US, CA, GB, AU, DE]</xbar.var>
# Support: contact@thejobsapi.com
# For Account mode, supply THEJOBSAPI_KEY in xbar's environment.

import json
import os
from urllib.error import HTTPError
from urllib.parse import quote, urlencode, urlsplit
from urllib.request import Request, urlopen


def label(value):
    return " ".join((value or "").replace("|", "·").split()).lstrip("-")[:85]


def menu():
    mode = os.getenv("VAR_MODE", "Sample")
    title = os.getenv("VAR_TITLE", "").strip()
    params = {"limit": 8}
    if title:
        params["title"] = title
    headers = {}
    path = "demo/jobs"
    heading = "Daily US sample"
    if mode == "Account":
        key = os.getenv("THEJOBSAPI_KEY")
        if not key:
            print("Set THEJOBSAPI_KEY in xbar’s environment or choose Sample.")
            return
        path = "jobs"
        headers["Authorization"] = "Bearer " + key
        params["country"] = os.getenv("VAR_COUNTRY", "US")
        heading = "Account · " + label(params["country"])
    print(heading + (" · " + label(title) if title else "") + " | color=gray")
    req = Request("https://api.thejobsapi.com/v1/" + path + "?" + urlencode(params), headers=headers)
    with urlopen(req, timeout=10) as response:
        jobs = json.load(response)["jobs"]
    seen = set()
    for job in jobs:
        url = job.get("url") or ""
        parsed = urlsplit(url)
        if parsed.scheme != "https" or not parsed.hostname or url in seen:
            continue
        seen.add(url)
        print("---")
        print(label(job["title"]) + " | href=" + quote(url, safe=":/?%#=&+;,@~") + " length=58")
        places = job.get("locations") or [{}]
        detail = [label(job.get("organization")), label(places[0].get("label"))]
        print(" · ".join(filter(None, detail)) + " | size=12 color=gray length=60")
    if not seen:
        print("No matches today. Try a shorter title or clear the title filter.")


if __name__ == "__main__":
    print("Jobs\n---")
    try:
        menu()
    except HTTPError as exc:
        print("Check your account access." if exc.code in (401, 403) else f"Search unavailable (HTTP {exc.code}).")
    except (OSError, ValueError, KeyError, TypeError):
        print("Couldn’t load jobs. Try refreshing in a minute.")
    print("---\nRefresh jobs | refresh=true")
