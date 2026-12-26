#!/bin/bash
# <xbar.title>First Worker request</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Primitive Systems</xbar.author>
# <xbar.author.github>primitivesystemsdev</xbar.author.github>
# <xbar.desc>Watch one local First Worker request after closing the submitting terminal. The menu shows whether a result was saved.</xbar.desc>
# <xbar.dependencies>sqlite3,od</xbar.dependencies>
# <xbar.image>https://raw.githubusercontent.com/primitivesystemsdev/examples/f24606c4724de350d6cd6792246128f189781b4a/examples/own-function/xbar/first-worker.png</xbar.image>
# <xbar.abouturl>https://github.com/primitivesystemsdev/examples/tree/f24606c4724de350d6cd6792246128f189781b4a/examples/own-function/xbar</xbar.abouturl>
# <xbar.var>string(VAR_QUEUE=""): Absolute path to your local requests.sqlite file.</xbar.var>
# <xbar.var>string(VAR_REQUEST=""): Saved request ID. Use a non-sensitive ID since xbar saves preferences in plain text.</xbar.var>

# For @primitivesystemsdev/first-worker --example or --from. The invoice
# example uses invoice-worker/first-job/requests.sqlite and ID demo-1.
# Use only a trusted local queue. A separate worker must do the work.
set -uo pipefail
export LC_ALL=C

show() {
  printf '%s\n---\n%s\nRefresh now | refresh=true\n' "$1" "$2"
  exit 0
}

db=${VAR_QUEUE:-}
id=${VAR_REQUEST:-}
unset VAR_QUEUE VAR_REQUEST
[[ $db == /*/requests.sqlite && -n $id ]] ||
  show 'Job setup' 'Set the queue path and request ID in xbar preferences.'
[[ $id =~ ^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$ ]] ||
  show 'Job setup' 'Check the ID on your saved request.'
[[ -f $db && -r $db && ! -L $db ]] ||
  show 'Job unavailable' 'Check the original queue path and permissions.'

# Only open the default rollback-journal format. A read-only connection
# to a WAL database can still need shared-memory files.
header=$(/usr/bin/od -An -tu1 -j18 -N2 "$db" 2>/dev/null)
[[ $header =~ ^[[:space:]]*1[[:space:]]+1[[:space:]]*$ ]] ||
  show 'Job unavailable' 'Use a standard local First Worker queue.'

# Only the validated ASCII ID enters the query. Return a fixed label,
# never the ID, input, result, digest, queue path or diagnostic text.
state=$(printf '%s\n' "
  PRAGMA trusted_schema = OFF;
  PRAGMA query_only = ON;
  SELECT CASE
    WHEN result IS NULL AND sha256 IS NULL THEN 'pending'
    WHEN result IS NOT NULL AND length(sha256) = 64
         AND sha256 NOT GLOB '*[^0-9a-f]*' THEN 'saved'
  END FROM requests
  WHERE id = '$id' COLLATE BINARY
    AND (SELECT type FROM sqlite_schema WHERE name = 'requests') = 'table'
    AND (SELECT group_concat(name) FROM pragma_table_info('requests')) = 'id,binding,input,result,sha256';
" | /usr/bin/sqlite3 -batch -bail -safe -readonly -nofollow -init /dev/null "$db" 2>/dev/null) ||
  show 'Job unavailable' 'Check the queue or refresh if the database is busy.'

case $state in
  pending) show 'Job pending' 'No result yet. A worker may already be running.' ;;
  saved) show 'Result saved' 'Verify with result-checked using the original ID and input.' ;;
  *) show 'Job unknown' 'Check the original queue and ID. Do not resubmit.' ;;
esac
