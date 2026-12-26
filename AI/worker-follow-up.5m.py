#!/usr/bin/python3 -I
# <xbar.title>Skydive Worker follow-up</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Octer</xbar.author>
# <xbar.author.github>sleepfin</xbar.author.github>
# <xbar.desc>Count open skydive_worker tasks untouched for over 72 hours. Shows the next review window without displaying task text. Sample mode by default.</xbar.desc>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://octer-ai.github.io/skydive_worker/menu/</xbar.abouturl>
# <xbar.var>select(VAR_SOURCE="Sample"): Sample uses temporary in-memory data. Worker reads your local work log. [Sample, Worker]</xbar.var>
# <xbar.var>select(VAR_LANGUAGE="English"): Menu language. [English, Chinese]</xbar.var>

"""An opt-in, read-only view of skydive_worker's three-day review rule."""
import os
import sqlite3
import time
from contextlib import closing
from pathlib import Path

HOUR = 3600000
REVIEW = 72 * HOUR


def sample(now):
    db = sqlite3.connect(':memory:')
    db.execute('CREATE TABLE journal_tasks(updated, observed, finished, archive)')
    db.executemany('INSERT INTO journal_tasks VALUES(?, NULL, ?, NULL)', [
        ((now - age * HOUR) * 1000000, done)
        for age, done in [(76, 0), (70, 0), (2, 0), (80, 1)]
    ])
    return db


def local(path):
    # mode=ro also prevents accidentally creating a missing database.
    return sqlite3.connect(path.as_uri() + '?mode=ro', uri=True, timeout=1)


def counts(db, now):
    # Worker stores nanoseconds. Match the millisecond resolution in desk.html.
    db.execute('PRAGMA trusted_schema=OFF')
    db.execute('PRAGMA query_only=ON')
    return db.execute("""
        WITH tasks AS (
            SELECT COALESCE(NULLIF(updated,0), observed) / 1000000 AS stamp
            FROM journal_tasks WHERE finished=0 AND archive IS NULL
        )
        SELECT count(*),
               count(CASE WHEN stamp>0 AND stamp<? THEN 1 END),
               min(CASE WHEN stamp>=? THEN stamp END),
               count(CASE WHEN stamp IS NULL OR stamp<=0 THEN 1 END)
        FROM tasks
    """, (now - REVIEW, now - REVIEW)).fetchone()


def main():
    def tr(en, zh):
        return zh if os.getenv('VAR_LANGUAGE') == 'Chinese' else en

    now = time.time_ns() // 1000000
    live = os.getenv('VAR_SOURCE') == 'Worker'
    label = 'Worker' if live else tr('Sample', '示例')
    try:
        if live:
            path = Path.home() / 'Library/Application Support/FeishuSkydive/messages.sqlite'
            db = local(path)
        else:
            db = sample(now)
        with closing(db):
            total, stale, upcoming, unknown = counts(db, now)
    except (OSError, RuntimeError, sqlite3.Error):
        print('Worker ?')
        print('---')
        print(tr('Work log unavailable', '工作日志不可用'))
        print(tr('Check the installation and retry.', '请检查安装后重试。'))
    else:
        print(f'{label} {stale}/{total}')
        print('---')
        print(tr(f'{stale} of {total} open tasks untouched for over 72h',
                 f'{total} 条待办中有 {stale} 条超过 72 小时未更新'))
        if upcoming is not None:
            minutes = (upcoming + REVIEW - now) // 60000 + 1
            print(tr(f'Next check due within {minutes} min if unchanged',
                     f'若无更新，下一条将在 {minutes} 分钟内到期'))
        if unknown:
            print(tr(f'Unknown timestamps · {unknown}', f'{unknown} 条没有时间记录'))
        if not live:
            print(tr('Example only. Set Source to Worker for local counts.',
                     '仅为示例。选择 Worker 后显示本机数量。'))
    print('---')
    print(tr('Refresh', '刷新') + ' | refresh=true')


if __name__ == '__main__':
    main()
