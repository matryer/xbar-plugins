#!/bin/sh

# <xbar.title>Gift Price Ceiling</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Shop Nobi</xbar.author>
# <xbar.author.github>Locusive</xbar.author.github>
# <xbar.desc>Calculate how much an item can cost after allowing for shipping and estimated sales tax.</xbar.desc>
# <xbar.dependencies>sh,awk</xbar.dependencies>
# <xbar.var>string(GIFT_BUDGET_USD="30.00"): Total budget in USD</xbar.var>
# <xbar.var>string(GIFT_SHIPPING_USD="5.00"): Estimated shipping in USD</xbar.var>
# <xbar.var>string(GIFT_TAX_PERCENT="0"): Estimated item sales tax percent</xbar.var>

# Calculation is local. The optional menu item opens a link only when clicked.
LC_ALL=C /usr/bin/awk \
  -v budget="${GIFT_BUDGET_USD-30.00}" \
  -v shipping="${GIFT_SHIPPING_USD-5.00}" \
  -v tax_rate="${GIFT_TAX_PERCENT-0}" '
function hundredths(amount, parts, count, fraction) {
  count = split(amount, parts, ".")
  fraction = count == 1 ? 0 : parts[2] * (length(parts[2]) == 1 ? 10 : 1)
  return parts[1] * 100 + fraction
}
function valid_amount(amount) {
  return amount ~ /^[0-9]+([.][0-9][0-9]?)?$/ && length(amount) <= 9
}
function dollars(cents) {
  return sprintf("$%d.%02d", int(cents / 100), cents % 100)
}
BEGIN {
  if (!valid_amount(budget) || !valid_amount(shipping) || !valid_amount(tax_rate) || tax_rate > 100) {
    print "Gift budget: check settings"
    print "---"
    print "Enter USD amounts and a percentage from 0 to 100, with at most two decimal places."
    exit
  }

  budget_cents = hundredths(budget)
  shipping_cents = hundredths(shipping)
  tax_basis_points = hundredths(tax_rate)
  remaining_cents = budget_cents - shipping_cents
  if (remaining_cents < 0) {
    print "Shipping exceeds gift budget"
    exit
  }

  maximum_item_price = int(remaining_cents * 10000 / (10000 + tax_basis_points))
  print "Gift item max " dollars(maximum_item_price)
  print "---"
  print "Total budget: " dollars(budget_cents)
  print "Estimated shipping: " dollars(shipping_cents)
  printf "Estimated item sales tax: %.2f%%\n", tax_basis_points / 100
  print "Check any tax on shipping or extra fees at checkout."
  if (maximum_item_price >= 100) {
    print "Optional: compare gift ideas on Shop Nobi | href=https://nobi.ai/g/q6kg7"
  }
}'
