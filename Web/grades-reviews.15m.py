#!/usr/bin/env python3
# -*- coding: utf-8 -*-
#
# Grades.com Reviews for xbar: star rating, review count and reviews that need
# a reply for each of your businesses, right in the macOS menu bar.
#
#  <xbar.title>Grades.com Reviews</xbar.title>
#  <xbar.version>v1.0</xbar.version>
#  <xbar.author>Grades.com</xbar.author>
#  <xbar.author.github>mikemelen</xbar.author.github>
#  <xbar.desc>Star rating, review count and reviews that need a reply for each of your businesses on Grades.com, with the newest reviews in the dropdown.</xbar.desc>
#  <xbar.image>https://raw.githubusercontent.com/smart-sites/grades-xbar/main/preview.png</xbar.image>
#  <xbar.dependencies>python3</xbar.dependencies>
#  <xbar.abouturl>https://github.com/smart-sites/grades-xbar</xbar.abouturl>
#
#  <xbar.var>string(VAR_GRADES_API_KEY=""): Grades.com API key (gk_live_...). Create one at https://my.grades.com/connect with the companies:read and reviews:read scopes.</xbar.var>
#  <xbar.var>select(VAR_GRADES_MENU_BAR="each"): Menu bar shows each business in turn, or one combined total. [each, total]</xbar.var>
#  <xbar.var>number(VAR_GRADES_MAX_BUSINESSES=10): Most businesses to show (1 to 50).</xbar.var>
#  <xbar.var>number(VAR_GRADES_NEWEST_REVIEWS=3): Newest reviews listed per business (0 to 10).</xbar.var>
#
# Read-only: the plugin never posts, replies or contacts anyone. It uses the
# Grades.com Reviews API (https://app.grades.com/openapi.json). The key is read
# from the xbar variable above and is never printed.

import json
import os
import re
import sys
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timezone
from urllib.error import HTTPError, URLError
from urllib.parse import quote, urlencode, urlparse
from urllib.request import HTTPRedirectHandler, Request, build_opener

VERSION = "1.0"
DEFAULT_BASE = "https://app.grades.com/api/v1"
DASHBOARD = "https://my.grades.com"
KEY_PAGE = "https://my.grades.com/connect"
TIMEOUT = 20
UUID_RE = re.compile(r"^[0-9a-fA-F-]{8,64}$")


class GradesError(Exception):
    def __init__(self, message, status=None, fatal=False):
        Exception.__init__(self, message)
        self.message = message
        self.status = status
        self.fatal = fatal


class _NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None


def int_setting(name, default, low, high):
    try:
        value = int(float(os.environ.get(name, "") or default))
    except ValueError:
        value = default
    return max(low, min(high, value))


def api_base():
    base = (os.environ.get("GRADES_API_BASE") or DEFAULT_BASE).rstrip("/")
    parts = urlparse(base)
    local = parts.hostname in ("127.0.0.1", "localhost", "::1")
    if parts.scheme != "https" and not (parts.scheme == "http" and local):
        raise GradesError("GRADES_API_BASE must be an https URL.", fatal=True)
    return base


class Client(object):
    def __init__(self, key, base):
        self.key = key
        self.base = base
        self.opener = build_opener(_NoRedirect())

    def get(self, path, params=None):
        url = self.base + path
        if params:
            url += "?" + urlencode(params)
        req = Request(url, headers={
            "Authorization": "Bearer " + self.key,
            "Accept": "application/json",
            "User-Agent": "grades-xbar/" + VERSION,
        })
        try:
            resp = self.opener.open(req, timeout=TIMEOUT)
            body = resp.read()
        except HTTPError as err:
            raise self._error(err)
        except (URLError, OSError):
            raise GradesError("Could not reach Grades.com. Check the connection.", fatal=True)
        try:
            return json.loads(body.decode("utf-8"))
        except ValueError:
            raise GradesError("Grades.com sent an answer that could not be read.")

    @staticmethod
    def _error(err):
        status = err.code
        detail = ""
        try:
            data = json.loads(err.read().decode("utf-8"))
            detail = str(data.get("detail") or data.get("title") or "")
        except Exception:
            pass
        if status == 401:
            return GradesError("The API key was not accepted (HTTP 401).", status, fatal=True)
        if status == 403:
            return GradesError(detail or "The API key is missing a scope (HTTP 403).", status)
        if status == 404:
            return GradesError("Business not found (HTTP 404).", status)
        if status == 429:
            wait = err.headers.get("Retry-After") if err.headers else None
            msg = "Too many requests to Grades.com."
            if wait:
                msg += " Try again in %s seconds." % wait
            return GradesError(msg, status, fatal=True)
        if 300 <= status < 400:
            return GradesError("Grades.com answered with a redirect (HTTP %d)." % status, status, fatal=True)
        return GradesError("Grades.com had a problem (HTTP %d)." % status, status)


def clean(text, limit=None):
    """Make customer-written text safe for one xbar menu line."""
    text = re.sub(r"\s+", " ", str(text or "")).strip()
    text = text.replace("|", "/").lstrip("-").strip()
    if limit and len(text) > limit:
        text = text[:limit - 1].rstrip() + "\u2026"
    return text


def fmt_int(value):
    try:
        return "{:,}".format(int(value))
    except (TypeError, ValueError):
        return "0"


def fmt_rating(value):
    if value is None:
        return "-"
    try:
        return "%.1f" % float(value)
    except (TypeError, ValueError):
        return "-"


def stars(rating):
    try:
        n = int(round(float(rating)))
    except (TypeError, ValueError):
        return ""
    n = max(0, min(5, n))
    return "\u2605" * n + "\u2606" * (5 - n)


def ago(stamp, now=None):
    if not stamp:
        return ""
    try:
        when = datetime.strptime(str(stamp)[:19], "%Y-%m-%dT%H:%M:%S").replace(tzinfo=timezone.utc)
    except ValueError:
        return ""
    now = now or datetime.now(timezone.utc)
    secs = max(0, int((now - when).total_seconds()))
    if secs < 3600:
        return "%dm ago" % max(1, secs // 60)
    if secs < 86400:
        return "%dh ago" % (secs // 3600)
    if secs < 86400 * 60:
        return "%dd ago" % (secs // 86400)
    return "%s %d, %d" % (when.strftime("%b"), when.day, when.year)


def business_name(company):
    name = clean(company.get("name") or "Business", 60)
    nick = clean(company.get("location_nickname") or "", 40)
    if nick and nick.lower() not in name.lower():
        name = "%s (%s)" % (name, nick)
    return name


def list_companies(client, limit):
    companies, cursor = [], None
    while len(companies) < limit:
        params = {"limit": min(100, limit)}
        if cursor:
            params["cursor"] = cursor
        page = client.get("/companies", params)
        for item in page.get("data") or []:
            if item.get("uuid") and UUID_RE.match(str(item["uuid"])):
                companies.append(item)
        meta = page.get("meta") or {}
        cursor = meta.get("next_cursor")
        if not meta.get("has_more") or not cursor:
            break
    return companies[:limit]


def load_business(client, company, newest):
    path = "/companies/" + quote(str(company["uuid"]), safe="")
    out = {"company": company, "error": None}
    try:
        stats = (client.get(path + "/stats").get("data")) or {}
        unanswered = client.get(path + "/reviews", {
            "needs_reply": "true", "limit": 1, "include_total_quantity": "true",
        })
        out["rating"] = stats.get("average_rating")
        out["total"] = int(stats.get("total") or 0)
        out["unanswered"] = int((unanswered.get("meta") or {}).get("total") or 0)
        out["reviews"] = []
        if newest > 0:
            recent = client.get(path + "/reviews", {"limit": newest})
            out["reviews"] = (recent.get("data") or [])[:newest]
    except GradesError as err:
        if err.fatal:
            raise
        out["error"] = err.message
    return out


def review_line(review, now=None):
    rating = review.get("rating")
    if rating is not None:
        lead = stars(rating)
    elif review.get("recommendation") == "positive":
        lead = "Recommends"
    elif review.get("recommendation") == "negative":
        lead = "Does not recommend"
    else:
        lead = "Review"
    who = clean(review.get("author") or "A customer", 30)
    site = clean(review.get("site_name") or review.get("source_name") or "", 30)
    head = "%s %s" % (lead, who)
    if site:
        head += " on " + site
    when = ago(review.get("published_at"), now)
    if when:
        head += ", " + when
    text = review.get("text")
    body = clean(text, 160) if text else clean(review.get("text_notice") or "No text", 160)
    link = str(review.get("external_url") or "")
    if not link.startswith("https://"):
        link = DASHBOARD
    flag = " (needs reply)" if review.get("needs_reply") else ""
    return [
        "--%s%s | href=%s emojize=false ansi=false" % (head, flag, link),
        "--%s | href=%s size=12 length=70 emojize=false ansi=false" % (body or "No text", link),
    ]


def render_error(message, setup=False):
    lines = ["Grades.com %s | color=#cc2222" % ("?" if setup else "!"), "---"]
    if setup:
        lines += [
            "Add your Grades.com API key to start",
            "1. Create a key with companies:read and reviews:read | href=%s" % KEY_PAGE,
            "2. In xbar, open this plugin and paste it into VAR_GRADES_API_KEY | disabled=true",
        ]
    else:
        lines.append("%s | emojize=false" % clean(message, 120))
    lines += ["---", "Open Grades.com dashboard | href=%s" % DASHBOARD, "Refresh | refresh=true"]
    return lines


def render(results, mode, now=None):
    if not results:
        return ["Grades.com", "---", "No businesses on this key yet | href=%s" % DASHBOARD,
                "---", "Open Grades.com dashboard | href=%s" % DASHBOARD, "Refresh | refresh=true"]
    loaded = [r for r in results if not r["error"]]
    multi = len(results) > 1
    bar = []
    if mode == "total" or not loaded:
        total = sum(r["total"] for r in loaded)
        rated = [r for r in loaded if r["rating"] is not None and r["total"] > 0]
        weight = sum(r["total"] for r in rated)
        avg = (sum(float(r["rating"]) * r["total"] for r in rated) / weight) if weight else None
        unanswered = sum(r["unanswered"] for r in loaded)
        line = "\u2605 %s (%s)" % (fmt_rating(avg), fmt_int(total))
        if unanswered:
            line += " \u00b7 %s to reply" % fmt_int(unanswered)
        bar.append(line + " | dropdown=false")
    else:
        for r in loaded:
            line = "\u2605 %s (%s)" % (fmt_rating(r["rating"]), fmt_int(r["total"]))
            if r["unanswered"]:
                line += " \u00b7 %s to reply" % fmt_int(r["unanswered"])
            if multi:
                line = clean(r["company"].get("name") or "", 18) + " " + line
            bar.append(line + " | dropdown=false emojize=false")
    lines = bar + ["---"]
    for r in results:
        name = business_name(r["company"])
        lines.append("%s | href=%s emojize=false" % (name, DASHBOARD))
        if r["error"]:
            lines.append("Could not load: %s | color=#cc2222 emojize=false" % clean(r["error"], 90))
            lines.append("---")
            continue
        lines.append("\u2605 %s from %s reviews | href=%s" % (fmt_rating(r["rating"]), fmt_int(r["total"]), DASHBOARD))
        if r["unanswered"]:
            lines.append("%s need a reply | href=%s color=#e67e22" % (fmt_int(r["unanswered"]), DASHBOARD))
        else:
            lines.append("No reviews need a reply | disabled=true")
        if r["reviews"]:
            lines.append("Newest reviews")
            for review in r["reviews"]:
                lines += review_line(review, now)
        lines.append("---")
    lines += ["Open Grades.com dashboard | href=%s" % DASHBOARD, "Refresh | refresh=true"]
    return lines


def main():
    key = (os.environ.get("VAR_GRADES_API_KEY") or "").strip()
    if not key:
        return render_error("", setup=True)
    try:
        client = Client(key, api_base())
        companies = list_companies(client, int_setting("VAR_GRADES_MAX_BUSINESSES", 10, 1, 50))
        newest = int_setting("VAR_GRADES_NEWEST_REVIEWS", 3, 0, 10)
        with ThreadPoolExecutor(max_workers=4) as pool:
            results = list(pool.map(lambda c: load_business(client, c, newest), companies))
    except GradesError as err:
        return render_error(err.message)
    mode = (os.environ.get("VAR_GRADES_MENU_BAR") or "each").strip().lower()
    return render(results, "total" if mode == "total" else "each")


if __name__ == "__main__":
    out = "\n".join(main()) + "\n"
    try:
        sys.stdout.buffer.write(out.encode("utf-8"))
    except AttributeError:
        sys.stdout.write(out)
