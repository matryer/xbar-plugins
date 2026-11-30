#!/usr/bin/env python3

# <xbar.title>SwitchBot Meters</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Jean Galea</xbar.author>
# <xbar.author.github>jgalea</xbar.author.github>
# <xbar.desc>CO2, temperature and humidity from SwitchBot meters via the SwitchBot cloud API. Needs a SwitchBot hub.</xbar.desc>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://github.com/OpenWonderLabs/SwitchBotAPI</xbar.abouturl>
# <xbar.var>string(VAR_SWITCHBOT_TOKEN=""): Token from the SwitchBot app (Profile > Preferences > About, tap App Version 10 times, then Developer Options).</xbar.var>
# <xbar.var>string(VAR_SWITCHBOT_SECRET=""): Secret key from the same Developer Options screen.</xbar.var>
# <xbar.var>select(VAR_TEMP_UNIT="C"): Temperature unit. [C, F]</xbar.var>
# <xbar.var>number(VAR_CO2_WARN=800): CO2 level (ppm) that turns the menu bar orange.</xbar.var>
# <xbar.var>number(VAR_CO2_ALERT=1200): CO2 level (ppm) that turns the menu bar red.</xbar.var>

import base64
import hashlib
import hmac
import json
import os
import time
import urllib.error
import urllib.request
import uuid

API = "https://api.switch-bot.com/v1.1"
SENSOR_TYPES = ("Meter", "WoIOSensor", "Hub 2", "Hub 3")

token = os.environ.get("VAR_SWITCHBOT_TOKEN", "").strip()
secret = os.environ.get("VAR_SWITCHBOT_SECRET", "").strip()
unit = os.environ.get("VAR_TEMP_UNIT", "C")
warn = float(os.environ.get("VAR_CO2_WARN") or 800)
alert = float(os.environ.get("VAR_CO2_ALERT") or 1200)


def fail(title, detail):
    print(f"{title} | color=gray")
    print("---")
    print(detail)
    print("Refresh | refresh=true")
    raise SystemExit


def call(path):
    t, nonce = str(int(time.time() * 1000)), str(uuid.uuid4())
    sign = base64.b64encode(hmac.new(secret.encode(), (token + t + nonce).encode(), hashlib.sha256).digest()).decode()
    req = urllib.request.Request(API + path, headers={"Authorization": token, "sign": sign, "t": t, "nonce": nonce})
    body = json.loads(urllib.request.urlopen(req, timeout=15).read())
    if body.get("statusCode") != 100:
        raise RuntimeError(body.get("message") or body.get("statusCode"))
    return body["body"]


def temp(c):
    return f"{c * 9 / 5 + 32:.1f}°F" if unit == "F" else f"{c:.1f}°C"


def num(v):
    return isinstance(v, (int, float)) and not isinstance(v, bool)


def clean(text):
    return " ".join(str(text).replace("|", "/").split())


if not token or not secret:
    fail("SwitchBot", "Set your token and secret in the plugin settings")

try:
    devices = [d for d in call("/devices").get("deviceList", []) if str(d.get("deviceType") or "").startswith(SENSOR_TYPES)]
except urllib.error.HTTPError as e:
    fail("SwitchBot ?", "Token or secret rejected" if e.code in (401, 403) else f"SwitchBot API error {e.code}")
except (urllib.error.URLError, TimeoutError, ValueError, RuntimeError) as e:
    fail("SwitchBot ?", clean(f"SwitchBot API unreachable: {e}"))

readings = []
for d in devices:
    try:
        status = call(f"/devices/{d['deviceId']}/status")
    except (urllib.error.URLError, TimeoutError, ValueError, RuntimeError):
        continue
    if num(status.get("temperature")):
        readings.append({**status, "name": clean(d.get("deviceName", "Meter"))})

if not readings:
    fail("SwitchBot", "No meters responded" if devices else "No meters found on this account")

co2 = max((r for r in readings if num(r.get("CO2"))), key=lambda r: r["CO2"], default=None)
lead = co2 or readings[0]
title = f"{lead['CO2']} ppm · {temp(lead['temperature'])}" if co2 else temp(lead["temperature"])
color = "red" if co2 and co2["CO2"] >= alert else "orange" if co2 and co2["CO2"] >= warn else None
print(title + (f" | color={color}" if color else ""))
print("---")
for r in readings:
    print(r["name"])
    parts = [f"CO2 {r['CO2']} ppm" if num(r.get("CO2")) else None, temp(r["temperature"]),
             f"{r['humidity']}% humidity" if num(r.get("humidity")) else None,
             f"battery {r['battery']}%" if num(r.get("battery")) else None]
    print(" · ".join(p for p in parts if p) + " | size=12")
print("---")
print("Refresh | refresh=true")
