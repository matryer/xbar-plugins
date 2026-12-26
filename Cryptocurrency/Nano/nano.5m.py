#!/usr/bin/env python3

# <xbar.title>Nano (XNO) price and balance</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>dhyabi2</xbar.author>
# <xbar.author.github>dhyabi2</xbar.author.github>
# <xbar.desc>Shows the Nano (XNO) price from CoinGecko and, if you set an account, its balance and incoming (receivable) amount read from a Nano node.</xbar.desc>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://docs.nano.org/</xbar.abouturl>
# <xbar.var>string(VAR_CURRENCY="usd"): Currency to show the price in (any CoinGecko vs_currency, e.g. usd, eur, btc).</xbar.var>
# <xbar.var>string(VAR_ACCOUNT=""): Optional nano_ account to show the balance of.</xbar.var>
# <xbar.var>string(VAR_NODE_URL="https://rainstorm.city/api"): Nano node RPC endpoint used for the balance.</xbar.var>

import json
import os
import re
import urllib.request
from decimal import Decimal

RAW_PER_XNO = Decimal(10) ** 30
ACCOUNT_RE = re.compile(r"^(?:nano|xrb)_[13][13456789abcdefghijkmnopqrstuwxyz]{59}$")
HEADERS = {"User-Agent": "xbar-nano-plugin", "Content-Type": "application/json", "Accept": "application/json"}


def request(url, payload=None):
    data = json.dumps(payload).encode() if payload is not None else None
    req = urllib.request.Request(url, data=data, headers=HEADERS)
    with urllib.request.urlopen(req, timeout=10) as response:
        return json.load(response)


def xno(raw):
    """Raw (1 XNO = 10^30 raw) to an XNO string with up to 6 decimals."""
    value = (Decimal(raw) / RAW_PER_XNO).quantize(Decimal("0.000001"))
    return format(value.normalize(), "f")


def main():
    currency = os.environ.get("VAR_CURRENCY", "usd").strip().lower() or "usd"
    account = os.environ.get("VAR_ACCOUNT", "").strip()
    node = os.environ.get("VAR_NODE_URL", "https://rainstorm.city/api").strip()

    try:
        prices = request(
            "https://api.coingecko.com/api/v3/simple/price?ids=nano&include_24hr_change=true&vs_currencies="
            + urllib.request.quote(currency)
        )["nano"]
        price = prices[currency]
        change = prices.get(currency + "_24h_change")
    except Exception:
        print("XNO ?")
        print("---")
        print("Could not reach CoinGecko | color=red")
        return

    print("XNO {:,.4f} {}".format(price, currency.upper()))
    print("---")
    if change is not None:
        print("24h: {:+.2f}% | color={}".format(change, "green" if change >= 0 else "red"))

    if account:
        if not ACCOUNT_RE.match(account):
            print("Account is not a valid nano_ address | color=red")
        else:
            try:
                info = request(node, {"action": "account_balance", "account": account})
                if "error" in info:
                    raise ValueError(info["error"])
                balance = Decimal(info["balance"]) / RAW_PER_XNO
                print("Balance: {} XNO".format(xno(info["balance"])))
                print("≈ {:,.2f} {}".format(balance * Decimal(str(price)), currency.upper()))
                if int(info.get("receivable", info.get("pending", "0"))) > 0:
                    print("Receivable: {} XNO".format(xno(info.get("receivable", info.get("pending")))))
            except Exception:
                print("Could not read the balance from the node | color=red")
            print("View account | href=https://nanexplorer.com/nano/account/" + account)

    print("Price chart | href=https://www.coingecko.com/en/coins/nano")


if __name__ == "__main__":
    main()
