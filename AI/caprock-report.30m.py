#!/usr/bin/env python3
# <xbar.title>Caprock Report</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Dima Solodukha</xbar.author>
# <xbar.author.github>dspv</xbar.author.github>
# <xbar.desc>Shows your `caprock report` in the menu bar: what your captured coding-agent usage comes to at API list prices. Read only.</xbar.desc>
# <xbar.dependencies>caprock</xbar.dependencies>
# <xbar.abouturl>https://caprock.dev/?ref=xbar-plugin</xbar.abouturl>

import json
import os
import shutil
import subprocess

# xbar starts plugins with a short PATH; add where Homebrew puts programs.
os.environ["PATH"] = os.environ.get("PATH", "") + ":/opt/homebrew/bin:/usr/local/bin"

INSTALL = "brew install --cask dspv/tap/caprock-app"


def run(*args):
    try:
        out = subprocess.run(["caprock", "report", *args], capture_output=True,
                             text=True, timeout=20)
    except (OSError, subprocess.SubprocessError):
        return None
    return out.stdout if out.returncode == 0 else None


def clean(line):
    # "|" starts parameters in xbar, and a leading "-" would make a submenu.
    return line.replace("|", "\u00a6").lstrip("-")


if shutil.which("caprock") is None:
    print("Caprock")
    print("---")
    print("Caprock is needed for this plugin")
    print(INSTALL + " | disabled=true")
    print("Get Caprock | href=https://caprock.dev/?ref=xbar-plugin")
    raise SystemExit

title = "Caprock"
raw = run("--json")
if raw:
    try:
        cost = json.loads(raw).get("cost_usd")
        if isinstance(cost, (int, float)):
            title = "${:,.0f}".format(cost)
    except ValueError:
        pass

print(title)
print("---")
text = run()
if text:
    for line in text.splitlines():
        if line.strip():
            print(clean(line) + " | trim=false")
else:
    print("No report yet: is Caprock running? | disabled=true")
print("---")
print("About Caprock | href=https://caprock.dev/?ref=xbar-menu")
