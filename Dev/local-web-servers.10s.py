#!/usr/bin/env python3
# <xbar.title>Local Web Servers</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Bas de G</xbar.author>
# <xbar.author.github>basdeg</xbar.author.github>
# <xbar.desc>Lists the websites running on this Mac right now. Click one to open it in your browser.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/basdeg/xbar-plugins/local-web-servers-assets/local-web-servers.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://github.com/matryer/xbar-plugins/blob/main/Dev/local-web-servers.10s.py</xbar.abouturl>
# <swiftbar.hideAbout>true</swiftbar.hideAbout>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
# <swiftbar.hideDisablePlugin>true</swiftbar.hideDisablePlugin>
#
# How it works:
# 1. lsof lists every TCP port one of your programs is listening on.
# 2. Each new port gets a request to http://127.0.0.1:<port>/. If an HTML page
#    comes back, it counts as a website. The answer is remembered per process
#    and port, so the same port is not asked again on every refresh.
# 3. The plugin only talks to this Mac itself (127.0.0.1), never to the internet.
#
# Works in SwiftBar and xbar. The refresh interval is in the file name (10s).

import json
import os
import re
import subprocess
import urllib.error
import urllib.request

CACHE = os.path.expanduser("~/Library/Caches/local-web-servers.json")
LOCAL = ("127.0.0.1", "[::1]", "*", "localhost")
TRIES = 3  # a port that does not answer is asked this many times before it is skipped
SWIFTBAR = "SWIFTBAR" in os.environ
RUN = "bash" if SWIFTBAR else "shell"  # xbar calls this parameter shell, SwiftBar bash


def run(*command):
    try:
        return subprocess.run(command, capture_output=True, text=True, timeout=5).stdout
    except Exception:
        return ""


def listeners():
    """Returns the program name for each (pid, port) that is listening."""
    found = {}
    pid = name = None
    for line in run("/usr/sbin/lsof", "-iTCP", "-sTCP:LISTEN", "-P", "-n", "-Fpcn").splitlines():
        kind, value = line[:1], line[1:]
        if kind == "p":
            pid = value
        elif kind == "c":
            name = value
        elif kind == "n" and ":" in value:
            address, port = value.rsplit(":", 1)
            if address in LOCAL and port.isdigit():
                found[(pid, port)] = name
    return found


def folder_of(pid):
    """The folder the program runs from; usually the project folder."""
    for line in run("/usr/sbin/lsof", "-a", "-p", pid, "-d", "cwd", "-Fn").splitlines():
        if line.startswith("n/"):
            return line[1:]
    return ""


def probe(port):
    """Asks for the page. Returns (answered, title); title is None if it is not a website."""
    try:
        try:
            response = urllib.request.urlopen("http://127.0.0.1:%s/" % port, timeout=1.5)
        except urllib.error.HTTPError as error:
            response = error  # an error page is still an answer from a web server
        with response:
            if "html" not in (response.headers.get("Content-Type") or ""):
                return True, None
            start = response.read(20000).decode("utf-8", "replace")
    except Exception:
        return False, None  # no answer (yet): too slow, or not HTTP at all
    title = re.search(r"<title[^>]*>(.*?)</title>", start, re.I | re.S)
    return True, (re.sub(r"\s+", " ", title.group(1)).strip() if title else "")


def clean(text):
    """SwiftBar and xbar use | as a separator; keep it out of the text."""
    return text.replace("|", "·").strip()


def main():
    try:
        with open(CACHE) as f:
            cache = json.load(f)
    except Exception:
        cache = {}

    fresh = {}
    sites = []
    for (pid, port), name in sorted(listeners().items(), key=lambda x: int(x[0][1])):
        key = "%s:%s" % (pid, port)
        entry = cache.get(key) or {"site": False, "title": "", "folder": "", "tries": 0, "done": False}
        if not entry["done"]:
            answered, title = probe(port)
            entry["tries"] += 1
            if title is not None:
                entry.update(site=True, title=title, folder=folder_of(pid), done=True)
            elif answered or entry["tries"] >= TRIES:
                entry["done"] = True
        fresh[key] = entry
        if entry["site"]:
            sites.append((pid, port, name, entry))

    try:
        with open(CACHE, "w") as f:
            json.dump(fresh, f)
    except Exception:
        pass

    count = str(len(sites)) if sites else ""
    print("%s | sfimage=globe" % count if SWIFTBAR else ("🌐 %s" % count).strip())
    print("---")
    if not sites:
        print("No local website is running | color=gray")
    for pid, port, name, entry in sites:
        url = "http://127.0.0.1:%s/" % port
        folder = entry["folder"]
        project = os.path.basename(folder.rstrip("/")) if folder not in ("", "/") else ""
        heading = clean(entry["title"] or project or name)
        print("%s   :%s | href=%s" % (heading, port, url))
        # The submenu belongs to the line above it, so it comes before the detail line.
        print("--Open in browser | href=%s" % url)
        if folder:
            print("--Show folder in Finder | %s=/usr/bin/open param1=%s terminal=false" % (RUN, json.dumps(folder)))
        print("-----")
        print("--Stop this server | %s=/bin/kill param1=%s terminal=false refresh=true color=red" % (RUN, pid))
        detail = "%s · %s" % (clean(project), clean(name)) if project and project != heading else clean(name)
        print("%s | size=11 color=gray href=%s" % (detail, url))
    print("---")
    print("Refresh | refresh=true")


main()
