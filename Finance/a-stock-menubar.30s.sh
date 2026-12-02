#!/bin/bash
# <xbar.title>A股行情</xbar.title>
# <xbar.version>v1.1</xbar.version>
# <xbar.author>Jawf</xbar.author>
# <xbar.author.github>Jawf</xbar.author.github>
# <xbar.desc>菜单栏显示 A 股自选股价格和涨跌幅，支持在菜单里增删自选股、切换刷新间隔、隐藏为图标。数据来自腾讯行情接口。</xbar.desc>
# <xbar.dependencies>bash,curl</xbar.dependencies>
# <xbar.abouturl>https://github.com/Jawf/a-stock-menubar</xbar.abouturl>
# <xbar.image>https://raw.githubusercontent.com/Jawf/a-stock-menubar/main/screenshot.png</xbar.image>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
# <swiftbar.hideLastUpdated>false</swiftbar.hideLastUpdated>
#
# SPDX-License-Identifier: Apache-2.0
#
# 刷新间隔由文件名决定（a-stock-menubar.30s.sh 即 30 秒），可在下拉菜单「刷新间隔」里切换，脚本会自动重命名自己。
# 自选股列表：~/.config/swiftbar-stock/stocks.txt，一行一个代码，第一行常驻菜单栏。

# ===== 配置 =====
LIST="$HOME/.config/swiftbar-stock/stocks.txt"
UP_COLOR="#e5484d"     # 涨：红
DOWN_COLOR="#30a46c"   # 跌：绿
# ================

SELF="$(cd "$(dirname "$0")" && pwd)/$(basename "$0")"
BASE=$(basename "$SELF")              # 如 stock.30s.sh
INTERVAL=$(echo "$BASE" | awk -F. 'NF >= 3 { print $(NF-1) }')
INTERVALS="10s 30s 1m 5m 15m"
NAMELEN_FILE="$(dirname "$LIST")/namelen"   # 菜单栏名称长度：2、3 或 all
NAMELEN=$(cat "$NAMELEN_FILE" 2>/dev/null)
case "$NAMELEN" in 2|3|all) ;; *) NAMELEN=2 ;; esac
HIDDEN_FILE="$(dirname "$LIST")/hidden"     # 存在即表示菜单栏只显示图标
HIDDEN=0; [ -f "$HIDDEN_FILE" ] && HIDDEN=1
ICON="chart.line.uptrend.xyaxis"           # 隐藏时显示的 SF Symbol 图标

# 菜单栏标题：隐藏模式下只显示图标，否则显示传入的文字
title() {
  if [ "$HIDDEN" = 1 ]; then echo " | sfimage=$ICON"; else echo "$1"; fi
}
# 隐藏模式下，下拉菜单第一项是“显示行情”
show_item() {
  [ "$HIDDEN" = 1 ] && { echo "显示行情 | bash=\"$SELF\" param1=show terminal=false refresh=true"; echo "---"; }
}
mkdir -p "$(dirname "$LIST")"
[ -f "$LIST" ] || printf 'sh600048\nsz000001\n' > "$LIST"

# ===== 去重：重装或更新后插件目录里可能有多份（如旧的 .1m.sh 和新装的 .30s.sh）=====
# 只保留修改时间最新的一份，再按保存的刷新间隔给它改名，这样重装不会丢掉用户选的间隔
DIR=$(dirname "$SELF")
PREFIX=${BASE%%.*}
EXT=${BASE##*.}
INTERVAL_FILE="$(dirname "$LIST")/interval"
for f in "$DIR/$PREFIX".*."$EXT"; do
  [ -e "$f" ] && [ "$f" != "$SELF" ] || continue
  # 对方更新，或修改时间相同时按文件名决出一份，避免两份同时运行时互删
  if [ "$f" -nt "$SELF" ] || { ! [ "$SELF" -nt "$f" ] && [[ "$f" > "$SELF" ]]; }; then
    rm -f "$SELF"
    exit 0
  fi
  rm -f "$f"
done
SAVED=$(cat "$INTERVAL_FILE" 2>/dev/null)
if [ -n "$SAVED" ] && [ "$SAVED" != "$INTERVAL" ] && [[ " $INTERVALS " == *" $SAVED "* ]] \
   && [ ! -e "$DIR/$PREFIX.$SAVED.$EXT" ]; then
  mv "$SELF" "$DIR/$PREFIX.$SAVED.$EXT"
  exit 0
fi

# 600048 -> sh600048；已带 sh/sz/bj 前缀的原样返回；无效返回空
normalize() {
  local c
  c=$(printf '%s' "$1" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')
  if [[ $c =~ ^(sh|sz|bj)[0-9]{6}$ ]]; then
    echo "$c"
  elif [[ $c =~ ^[0-9]{6}$ ]]; then
    case $c in
      92*|4*|8*)  echo "bj$c" ;;
      6*|9*|5*)   echo "sh$c" ;;
      0*|1*|2*|3*) echo "sz$c" ;;
    esac
  fi
}

notify() {
  /usr/bin/osascript -e 'on run argv' -e 'display notification (item 1 of argv) with title "自选股"' -e 'end run' "$1" >/dev/null 2>&1
}

rewrite() {  # 用 stdin 覆盖列表文件
  local tmp="$LIST.tmp"
  cat > "$tmp" && mv "$tmp" "$LIST"
}

canon() {  # 把列表统一成带前缀、去重的格式，保证删除/置顶/上移能匹配到手写的代码
  local l c out=""
  while IFS= read -r l || [ -n "$l" ]; do
    c=$(normalize "${l%%#*}")
    [ -n "$c" ] && ! printf '%s\n' "$out" | grep -qx "$c" && out="$out$c"$'\n'
  done < "$LIST"
  printf '%s' "$out" | rewrite
}

# ===== 菜单操作 =====
case "$1" in
  del|top|up) canon ;;
esac
case "$1" in
  add)
    input=$(/usr/bin/osascript -e 'text returned of (display dialog "输入股票代码，多个用逗号或空格分隔\n例如：600519, 000858, sh000001（上证指数）" default answer "" with title "添加自选股")' 2>/dev/null) || exit 0
    # 列表文件末尾没有换行时先补一个，避免追加到上一行
    [ -s "$LIST" ] && [ -n "$(tail -c1 "$LIST")" ] && echo >> "$LIST"
    bad=""
    for raw in $(printf '%s' "$input" | sed 's/，/ /g; s/,/ /g'); do
      code=$(normalize "$raw")
      if [ -z "$code" ]; then bad="$bad $raw"; continue; fi
      grep -qx "$code" "$LIST" && continue
      resp=$(/usr/bin/curl -s --max-time 5 "https://qt.gtimg.cn/q=$code")
      case "$resp" in
        *~*) echo "$code" >> "$LIST" ;;
        *)   bad="$bad $raw" ;;
      esac
    done
    [ -n "$bad" ] && notify "未找到这些代码:$bad"
    exit 0 ;;
  del)
    grep -vx "$2" "$LIST" | rewrite
    exit 0 ;;
  top)
    { echo "$2"; grep -vx "$2" "$LIST"; } | rewrite
    exit 0 ;;
  up)
    awk -v c="$2" '{a[NR]=$0} END {
      for (i = 2; i <= NR; i++) if (a[i] == c) { t = a[i-1]; a[i-1] = a[i]; a[i] = t; break }
      for (i = 1; i <= NR; i++) print a[i]
    }' "$LIST" | rewrite
    exit 0 ;;
  edit)
    open -t "$LIST"
    exit 0 ;;
  interval)  # 重命名插件文件来修改刷新间隔，SwiftBar 会自动重新加载
    case " $INTERVALS " in *" $2 "*) ;; *) exit 0 ;; esac
    echo "$2" > "$INTERVAL_FILE"
    [ "$2" = "$INTERVAL" ] && exit 0
    new="$(dirname "$SELF")/${BASE%%.*}.$2.${BASE##*.}"
    [ -e "$new" ] || mv "$SELF" "$new"
    exit 0 ;;
  namelen)
    case "$2" in 2|3|all) echo "$2" > "$NAMELEN_FILE" ;; esac
    exit 0 ;;
  hide)
    touch "$HIDDEN_FILE"
    exit 0 ;;
  show)
    rm -f "$HIDDEN_FILE"
    exit 0 ;;
esac

# ===== 读取列表并显示行情 =====
CODES=""
while IFS= read -r l || [ -n "$l" ]; do
  c=$(normalize "${l%%#*}")
  [ -n "$c" ] && CODES="$CODES${CODES:+,}$c"
done < "$LIST"

footer() {
  echo "---"
  echo "添加股票… | bash=\"$SELF\" param1=add terminal=false refresh=true"
  echo "编辑列表文件… | bash=\"$SELF\" param1=edit terminal=false"
  echo "刷新间隔：${INTERVAL:-未知}"
  for i in $INTERVALS; do
    if [ "$i" = "$INTERVAL" ]; then
      echo "--$i | checked=true"
    else
      echo "--$i | bash=\"$SELF\" param1=interval param2=$i terminal=false"
    fi
  done
  case "$NAMELEN" in all) cur="全部" ;; *) cur="${NAMELEN} 个字" ;; esac
  echo "名称长度：$cur"
  for v in 2 3 all; do
    case "$v" in all) label="全部" ;; *) label="$v 个字" ;; esac
    if [ "$v" = "$NAMELEN" ]; then
      echo "--$label | checked=true"
    else
      echo "--$label | bash=\"$SELF\" param1=namelen param2=$v terminal=false refresh=true"
    fi
  done
  [ "$HIDDEN" = 0 ] && echo "隐藏为图标 | bash=\"$SELF\" param1=hide terminal=false refresh=true"
  echo "---"
  echo "更新于 $(date '+%H:%M:%S')"
  echo "立即刷新 | refresh=true"
}

if [ -z "$CODES" ]; then
  title "自选股"
  echo "---"
  show_item
  echo "列表为空"
  footer
  exit 0
fi

DATA=$(/usr/bin/curl -s --max-time 5 "https://qt.gtimg.cn/q=${CODES}" | /usr/bin/iconv -f GBK -t UTF-8)

if [ -z "$DATA" ]; then
  title "行情 --"
  echo "---"
  show_item
  echo "获取行情失败，请检查网络"
  footer
  exit 0
fi

# 菜单栏名称按设置截取（2 个字 / 3 个字 / 全部）。macOS 自带 awk 按字节截取会截断汉字，所以在 bash 里按 UTF-8 字符截取
# LC_ALL 只在子 shell 里改，是有意为之，避免影响后面按字节处理的 awk
# shellcheck disable=SC2030
SHORT=$(
  export LC_ALL=en_US.UTF-8
  while IFS='~' read -r _ nm _; do
    [ -z "$nm" ] && continue
    if [ "$NAMELEN" = "all" ]; then printf '%s~' "$nm"; else printf '%s~' "${nm:0:$NAMELEN}"; fi
  done <<< "$DATA"
)

# 下拉列表的完整名称用全角空格补齐到 4 个字，让后面的代码和数字列对齐
# shellcheck disable=SC2031
PADDED=$(
  export LC_ALL=en_US.UTF-8
  while IFS='~' read -r _ nm _; do
    [ -z "$nm" ] && continue
    # 按原始长度算出要补几个，循环次数固定；不在拼接后重新取长度，
    # 因为 SwiftBar 环境下 bash 3.2 对拼接结果的长度计算不可靠，曾导致死循环
    len=${#nm}; pad=""
    for ((k = len; k < 4; k++)); do pad="$pad"$'\xe3\x80\x80'; done   # U+3000 全角空格
    printf '%s%s~' "$nm" "$pad"
  done <<< "$DATA"
)

echo "$DATA" | /usr/bin/awk -F'~' -v up="$UP_COLOR" -v down="$DOWN_COLOR" -v self="$SELF" -v short="$SHORT" -v padded="$PADDED" -v hidden="$HIDDEN" -v icon="$ICON" '
BEGIN { split(short, sn, "~"); split(padded, pn, "~") }
/~/ {
  full = $1; sub(/^[^v]*v_/, "", full); sub(/=.*/, "", full)   # 如 sh600048
  name = $2; code = $3; price = $4; chg = $32; pct = $33
  color = (chg + 0 > 0) ? up : ((chg + 0 < 0) ? down : "")
  sign = (chg + 0 > 0) ? "+" : ""
  n++
  bar[n] = sprintf("%s %s %s%s%%", sn[n], price, sign, pct)
  # 价格、涨跌额、涨跌幅右对齐成固定宽度，配合等宽字体 Menlo 对齐各列
  line[n] = sprintf("%s %s %9s %8s %8s | font=Menlo size=13%s", pn[n], code, price, sign chg, sign pct "%", color ? " color=" color : "")
  barcolor[n] = color
  id[n] = full
}
END {
  if (n == 0) { print (hidden ? " | sfimage=" icon : "行情 --"); print "---"; print "未解析到数据，请检查代码配置"; exit }
  if (hidden) {
    print " | sfimage=" icon
    print "---"
    print "显示行情 | bash=\"" self "\" param1=show terminal=false refresh=true"
    print "---"
  } else {
    printf "%s%s\n", bar[1], barcolor[1] ? " | color=" barcolor[1] : ""
    print "---"
  }
  act = " | bash=\"" self "\" terminal=false refresh=true param2=%s param1="
  for (i = 1; i <= n; i++) {
    print line[i]
    if (i > 1) printf "--置顶到菜单栏" act "top\n", id[i]
    if (i > 1) printf "--上移" act "up\n", id[i]
    printf "--删除" act "del\n", id[i]
  }
}'

footer
