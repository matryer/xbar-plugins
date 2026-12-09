#!/bin/bash
#
# <xbar.title>Exchange Rates</xbar.title>
# <xbar.version>v1.1</xbar.version>
# <xbar.author>Mehmet Akif Tütüncü</xbar.author>
# <xbar.author.github>makiftutuncu</xbar.author.github>
# <xbar.image>https://github.com/makiftutuncu/exchange-bitbar/raw/master/Screenshot.png</xbar.image>
# <xbar.desc>This is a BitBar plugin for showing exchange rates of currencies in your menu bar. Rates are the latest ECB reference rates. See https://github.com/makiftutuncu/exchange-bitbar#configuration for configuration.</xbar.desc>
# <xbar.dependencies>shell,curl,jq</xbar.dependencies>
#
# Exchange Rates by Mehmet Akif Tütüncü
#
# This is a BitBar plugin for showing exchange rates of currencies in your menu bar.
# See https://github.com/makiftutuncu/exchange-bitbar#configuration for configuration.

export PATH="/usr/local/bin:/opt/homebrew/bin:$PATH"

# Currency pairs for which rates will show as array
CURRENCY_PAIRS=("USD-TRY" "EUR-TRY")

for pair in "${CURRENCY_PAIRS[@]}";
do
  SOURCE="${pair%-*}"
  TARGET="${pair#*-}"
  RATE=$(curl -s "https://allratestoday.com/api/open/latest/$SOURCE" | jq -r --arg target "$TARGET" '.rates[$target] // empty')
  if [ -n "$RATE" ]; then
    printf "💵 %s-%s: %0.3f\n" "$SOURCE" "$TARGET" "$RATE"
  else
    printf "💵 %s-%s: n/a\n" "$SOURCE" "$TARGET"
  fi
done
