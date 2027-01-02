#!/usr/bin/env python3
# <xbar.title>DarkEye Domain Exposure</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Juan Manuel Tejada</xbar.author>
# <xbar.author.github>juanmill4</xbar.author.github>
# <xbar.desc>Shows where your domain appears in ransomware leaks, data breaches, stealer logs and leaked lead lists.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/matryer/xbar-plugins/main/.images/darkeye-domain-exposure.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://darkeye.io</xbar.abouturl>
#
# <xbar.var>string(DARKEYE_DOMAIN=""): Domain to check, such as example.com. Use one you own or are authorized to monitor.</xbar.var>
# <xbar.var>string(HIBR_API_KEY=""): Have I Been Ransomed? API token (haveibeenransom.com/howapi). Leave empty to skip this service.</xbar.var>
# <xbar.var>string(BREACH_HOUSE_API_KEY=""): Breach House API token (breach.house/docs). Leave empty to skip this service.</xbar.var>
"""xbar plugin for the two DarkEye services.

Have I Been Ransomed? looks inside the leaks for data tied to the domain.
Breach House lists what ransomware groups and leak sources publish.

Each service has its own optional key and gets one request per refresh. Both
APIs have a daily limit, so keep the refresh at a few hours or more.

Standard library only.
"""

import json
import os
import re
import urllib.error
import urllib.parse
import urllib.request

HIBR = "https://haveibeenransom.com"
BREACH_HOUSE = "https://breach.house"
MAX_SHOWN = 8
DOMAIN = re.compile(r"([a-z0-9]([a-z0-9-]*[a-z0-9])?\.)+[a-z][a-z0-9-]*[a-z0-9]")
HIBR_TYPES = {"ransomware_leak": "ransomware", "traditional_breach": "breach"}
BREACH_HOUSE_SECTIONS = (
    ("ransomware", "ransomware"),
    ("breaches", "breach"),
    ("stealers", "stealer logs"),
    ("leads", "lead list"),
)


class ServiceError(Exception):
    pass


class NoRedirect(urllib.request.HTTPRedirectHandler):
    """A redirect would send the API key to another address."""

    def redirect_request(self, *args, **kwargs):
        return None


def clean(value):
    # "|" starts the xbar parameters, and a leading "-" opens a submenu.
    text = value if isinstance(value, str) else ""
    text = "".join(c if c.isprintable() else " " for c in text.replace("|", "¦"))
    return " ".join(text.split()).lstrip("- ")


def get_json(url, key):
    request = urllib.request.Request(
        url,
        headers={
            "Authorization": "Bearer " + key,
            "Accept": "application/json",
            "User-Agent": "xbar-darkeye/1.0",
        },
    )
    try:
        with urllib.request.build_opener(NoRedirect).open(request, timeout=20) as reply:
            data = json.loads(reply.read().decode("utf-8"))
    except urllib.error.HTTPError as error:
        if error.code in (401, 403):
            raise ServiceError("API key not accepted (%d)" % error.code)
        if error.code == 429:
            raise ServiceError("Daily request limit reached")
        raise ServiceError("No valid answer from the API (%d)" % error.code)
    except ValueError:
        raise ServiceError("No valid answer from the API")
    except OSError:
        raise ServiceError("Could not connect")
    if not isinstance(data, dict):
        raise ServiceError("No valid answer from the API")
    return data


def rows(value):
    return [row for row in value if isinstance(row, dict)] if isinstance(value, list) else []


def record(row, kind):
    found = re.match(r"\d{4}-\d{2}-\d{2}", str(row.get("discovered") or ""))
    return {
        "title": clean(row.get("post_title")) or "Untitled",
        "kind": kind,
        "source": clean(row.get("group_name")),
        "date": found.group() if found else "",
    }


def search_hibr(domain, key):
    """Returns the total and the records of the first page."""
    data = get_json("%s/api/metadata/domain/%s" % (HIBR, domain), key)
    pagination = data.get("pagination")
    total = pagination.get("total_sources") if isinstance(pagination, dict) else None
    if isinstance(total, bool) or not isinstance(total, int):
        raise ServiceError("No valid answer from the API")
    found = [record(row, HIBR_TYPES.get(row.get("leak_type"), "leak")) for row in rows(data.get("results"))]
    return total, False, found


def search_breach_house(domain, key):
    """The search is free text: keep the records about this domain and its subdomains."""
    query = urllib.parse.urlencode({"q": domain, "limit": 200})
    data = get_json("%s/api/v1/search?%s" % (BREACH_HOUSE, query), key)
    name = re.escape(domain)
    site = re.compile(r"(https?://)?([a-z0-9_-]+\.)*" + name + r"\.?(:\d+)?([/?#].*)?", re.I)
    title = re.compile(r"(^|[^a-z0-9_-])" + name + r"($|[^a-z0-9._-]|\.($|[^a-z0-9]))", re.I)
    found = []
    more = False
    for section, kind in BREACH_HOUSE_SECTIONS:
        block = data.get(section)
        if not isinstance(block, dict) or not isinstance(block.get("results"), list):
            if section == "ransomware":
                raise ServiceError("No valid answer from the API")
            continue
        results = rows(block["results"])
        if isinstance(block.get("total"), int) and block["total"] > len(results):
            more = True
        for row in results:
            website = str(row.get("website") or "").strip()
            about = site.fullmatch(website) if website else title.search(str(row.get("post_title") or ""))
            if about:
                found.append(record(row, kind))
    return len(found), more, found


def section(name, link, unit, result):
    """Menu lines of one service."""
    if isinstance(result, ServiceError):
        return ["%s | href=%s" % (name, link), str(result)]
    total, more, found = result
    count = "%d%s %s%s" % (total, "+" if more else "", unit, "" if total == 1 and not more else "s")
    lines = ["%s: %s | href=%s" % (name, count, link)]
    found = sorted(found, key=lambda item: item["date"], reverse=True)
    for item in found[:MAX_SHOWN]:
        details = " · ".join(part for part in (item["kind"], item["source"], item["date"]) if part)
        lines.append("%s | length=60 emojize=false ansi=false" % item["title"])
        lines.append("-- %s | emojize=false ansi=false" % details)
    if total > MAX_SHOWN:
        lines.append("%d more | href=%s" % (total - MAX_SHOWN, link))
    return lines


def main():
    domain = os.environ.get("DARKEYE_DOMAIN", "").strip().lower()
    hibr_key = os.environ.get("HIBR_API_KEY", "").strip()
    breach_house_key = os.environ.get("BREACH_HOUSE_API_KEY", "").strip()

    if not DOMAIN.fullmatch(domain) or not (hibr_key or breach_house_key):
        print("DarkEye ?")
        print("---")
        if not DOMAIN.fullmatch(domain):
            print("Set DARKEYE_DOMAIN to a domain, such as example.com")
        if not (hibr_key or breach_house_key):
            print("Add a key for Have I Been Ransomed? | href=%s/howapi" % HIBR)
            print("Add a key for Breach House | href=%s/docs" % BREACH_HOUSE)
        return

    services = []
    if hibr_key:
        services.append(("Have I Been Ransomed?", HIBR, "leak", search_hibr, hibr_key))
    if breach_house_key:
        link = "%s/?q=%s" % (BREACH_HOUSE, domain)
        services.append(("Breach House", link, "listing", search_breach_house, breach_house_key))

    records = 0
    more = failed = False
    menu = []
    for name, link, unit, search, key in services:
        try:
            result = search(domain, key)
            records += result[0]
            more = more or result[1]
        except ServiceError as error:
            result = error
            failed = True
        menu += ["---"] + section(name, link, unit, result)

    count = "%d%s" % (records, "+" if more else "")
    if failed:
        count = count + " !" if records else "!"
    print("DarkEye " + count)
    print("---")
    print(domain)
    print("\n".join(menu))
    print("---")
    print("Refresh | refresh=true")


if __name__ == "__main__":
    main()
