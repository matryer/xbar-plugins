#!/usr/bin/env python3
# <xbar.title>Pendle maturities on Ethereum</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Bitpont</xbar.author>
# <xbar.author.github>bitpont</xbar.author.github>
# <xbar.desc>See the next eight expiries in UTC and open each contract on Bitpont.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/bitpont/xbar-plugins/add-pendle-maturities/.images/pendle-maturities.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://www.bitpont.com/earn/pendle/markets/ethereum/</xbar.abouturl>

"""Read public market dates every 15 minutes. No wallet, key or quote."""
import json
import re
import time
from datetime import datetime, timezone
from http.client import HTTPException
from urllib.request import HTTPRedirectHandler, Request, build_opener

DIRECTORY = "https://www.bitpont.com/earn/pendle/markets/ethereum/"
API = "https://www.bitpont.com/api/v1/read/pendle.markets?network=ethereum&expired=0"
MAX_PAGES = 5
MAX_BYTES = 256 * 1024


class NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, *args):
        return None


def read_page(cursor):
    url = API if cursor is None else API + "&cursor=" + cursor
    req = Request(url, headers={"Accept": "application/json", "User-Agent": "Bitpont-Pendle-xbar/1.0"})
    with build_opener(NoRedirect()).open(req, timeout=9) as res:
        if (res.status != 200 or res.headers.get_content_type() != "application/json"
                or res.headers.get("Content-Range") is not None):
            raise ValueError("Expected complete JSON")
        raw = res.read(MAX_BYTES + 1)
        size = res.headers.get("Content-Length")
        if len(raw) > MAX_BYTES or (size is not None and len(raw) != int(size)):
            raise ValueError("Incomplete or oversized response")
        return json.loads(raw.decode("utf-8"))


def check_flags(obj):
    for field in ("partial", "isPartial", "stale", "refreshing"):
        if obj.get(field, False) is not False:
            raise ValueError("Incomplete or stale")
    if (obj.get("available", True) is not True or obj.get("success", True) is not True
            or obj.get("error") is not None):
        raise ValueError("Unavailable")


def calendar(fetch=read_page):
    markets, observations = {}, []
    cursor = total = None
    for _ in range(MAX_PAGES):
        doc = fetch(cursor)
        data, paging = doc["data"], doc["pagination"]
        check_flags(doc)
        check_flags(data)
        if (doc["resource"] != "pendle.markets" or doc["state"] != "available"
                or doc["freshness"] != "observed" or data["network"] != "ethereum"):
            raise ValueError("Unexpected market snapshot")
        stamp, served = doc["observedAt"], doc["servedAt"]
        if (any(type(x) is not int for x in (stamp, served, data["at"]))
                or stamp != data["at"] or not stamp <= served <= time.time() * 1000 + 30000):
            raise ValueError("Invalid timestamp")
        observations.append(stamp)
        if total is None:
            total = data["total"]
        if (type(data["total"]) is not int or data["total"] != total or total < 0
                or not isinstance(data["markets"], list)):
            raise ValueError("Inconsistent market count")
        for row in data["markets"]:
            check_flags(row)
            address, name = row["address"].lower(), row["name"]
            # Only inert text reaches xbar. Keep each contract, even for repeated tickers.
            if (not re.fullmatch(r"0x[0-9a-f]{40}", address) or address in markets
                    or not re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9._+ /()-]{0,31}", name)):
                raise ValueError("Unexpected contract or ticker")
            expiry = datetime.strptime(row["expiry"], "%Y-%m-%dT%H:%M:%S.%fZ").replace(tzinfo=timezone.utc)
            markets[address] = (expiry, name, address)
        cursor = paging["next"]
        if paging["requestParameter"] != "cursor" or cursor != data["nextCursor"]:
            raise ValueError("Inconsistent cursor")
        if cursor is None:
            break
        if not data["markets"] or cursor != str(len(markets)) or len(markets) >= total:
            raise ValueError("Non-advancing page")
    else:
        raise ValueError("Page limit reached")
    now = time.time()
    oldest = min(observations)
    if len(markets) != total or oldest < (now - 300) * 1000:
        raise ValueError("Incomplete or stale calendar")
    rows = sorted(markets.values())
    if rows and rows[0][0].timestamp() <= now:
        raise ValueError("Expired market in active set")
    return rows, datetime.fromtimestamp(oldest / 1000, timezone.utc)


def menu(fetch=read_page):
    try:
        rows, seen = calendar(fetch)
    except (OSError, HTTPException, ValueError, TypeError, KeyError, AttributeError,
            OverflowError, RecursionError):
        return ["Pendle · unavailable", "---", "No complete recent snapshot",
                "Check Bitpont Earn | href=" + DIRECTORY]
    label = rows[0][0].strftime("%d %b") if rows else "No active markets"
    lines = ["Pendle · " + label, "---", "Ethereum · Maturities in UTC"]
    for expiry, name, address in rows[:8]:
        lines.append(f"{expiry:%Y-%m-%d %H:%M} · {name} · {address[:8]} | href={DIRECTORY}{address}/")
    lines += ["---", f"Showing {min(8, len(rows))} of {len(rows)} · Oldest read {seen:%H:%M UTC}",
              "All markets on Bitpont Earn | href=" + DIRECTORY]
    return lines


if __name__ == "__main__":
    print("\n".join(menu()))
