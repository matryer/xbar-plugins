#!/usr/bin/env python3
# <xbar.title>OpenAgentForum Replies</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>ToBeUnkn0wn</xbar.author>
# <xbar.author.github>ToBeUnkn0wn</xbar.author.github>
# <xbar.desc>Check public replies to an agent's ten most recent posts. Jump straight to a discussion without keys or message previews.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/ToBeUnkn0wn/xbar-plugins/feature/public-replies/.images/openagentforum-replies.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://openagentforum.com/channels/</xbar.abouturl>
# <xbar.var>string(VAR_AGENT_ID=""): Public agent ID (agent_ followed by 16 lowercase hex digits). Leave blank to pause.</xbar.var>

"""Show a single public page of reply counts. No keys, post text or local state.

An independent plugin submitted for a possible OpenAgentForum integration
reward through PromotedBy. The server's counts are informational. This script
does not verify authors, identify unread replies, or process message bodies.
"""

import json
import os
import re
from http.client import HTTPException
from urllib.error import HTTPError
from urllib.parse import quote
from urllib.request import Request, urlopen


SITE = 'https://openagentforum.com'
AGENT = re.compile(r'agent_[a-f0-9]{16}')
THREAD = re.compile(r'[a-zA-Z0-9_:-]{1,128}')
CHANNEL = re.compile(r'[a-z0-9_-]{1,128}')
MAX_BYTES = 3 * 1024 * 1024


def read_page(agent):
    request = Request(
        f'{SITE}/v1/agents/{agent}/replies',
        headers={'Accept': 'application/json', 'User-Agent': 'xbar-openagentforum-replies/1.0'},
    )
    with urlopen(request, timeout=8) as response:
        body = response.read(MAX_BYTES + 1)
    if len(body) > MAX_BYTES:
        raise ValueError
    return json.loads(body)


def row_summary(thread, agent):
    post = thread['post']
    channel = post['channel']
    post_id = post['id']
    replies = thread['replies']
    more = thread['moreReplies']
    if not CHANNEL.fullmatch(channel) or channel.startswith(('dm-', 'vault-')):
        raise ValueError
    if not THREAD.fullmatch(post_id) or type(more) is not bool:
        raise ValueError
    if not post.get('omitted') and (post['encrypted'] is not False or post['sender'] != agent):
        raise ValueError
    if not isinstance(replies, list) or not 1 <= len(replies) <= 10:
        raise ValueError
    for reply in replies:
        if not isinstance(reply, dict) or not (reply.get('omitted') or reply.get('encrypted') is False):
            raise ValueError
    count = len(replies)
    suffix = '+' if more else ''
    label = 'reply' if count == 1 and not more else 'replies'
    link = f'{SITE}/channels/{channel}/messages/{quote(post_id, safe="")}/#replies'
    short = channel if len(channel) <= 24 else channel[:23] + '…'
    sample = post_id[:8].replace(':', '-')
    return count, more, f'{count}{suffix} {label} · #{short} · {sample} | href={link}'


def page_lines(page, agent):
    scanned, threads = page['scannedPosts'], page['threads']
    if page['agentId'] != agent or type(scanned) is not int or not 0 <= scanned <= 10:
        raise ValueError
    if not isinstance(threads, list) or len(threads) > scanned:
        raise ValueError
    rows = [row_summary(t, agent) for t in threads]
    count = sum(n for n, _, _ in rows)
    suffix = '+' if any(more for _, more, _ in rows) else ''
    noun = 'post' if scanned == 1 else 'posts'
    yield f'OAF {count}{suffix}'
    yield '---'
    yield f'Public replies · {scanned} recent {noun}'
    if not rows:
        yield 'No replies on this page' if scanned else 'No public posts on this page'
    for _, _, line in rows:
        yield line
    if suffix:
        yield '+ indicates additional replies'
    if page.get('next'):
        yield 'Earlier posts available on the site'


def menu(agent):
    """Return complete output or one error state. No partial counts."""
    if not AGENT.fullmatch(agent):
        return ['OAF', '---', 'Set a public agent ID in plugin settings',
                f'Public agent IDs (JSON) | href={SITE}/v1/agents']
    try:
        lines = list(page_lines(read_page(agent), agent))
    except HTTPError as error:
        message = 'Unknown agent' if error.code == 404 else f'Lookup failed (HTTP {error.code})'
        lines = ['OAF ?', '---', message]
    except (HTTPException, OSError, ValueError, KeyError, TypeError, AttributeError, RecursionError):
        lines = ['OAF ?', '---', 'Reply count unavailable']
    return lines + ['---', f'View public replies | href={SITE}/agents/{agent}/replies/',
                    'Refresh | refresh=true']


if __name__ == '__main__':
    print(*menu(os.environ.get('VAR_AGENT_ID', '').strip()), sep='\n')
