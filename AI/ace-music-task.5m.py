#!/usr/bin/env python3
# <xbar.title>ACE Music</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>Ace Data Cloud</xbar.author>
# <xbar.author.github>acedatacloud-dev</xbar.author.github>
# <xbar.desc>Follow an existing ACE Music task and play completed tracks.</xbar.desc>
# <xbar.image>https://cdn.acedata.cloud/acemusic-icon-52deddfc87b9.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://docs.acedata.cloud/en/mcp/acemusic</xbar.abouturl>
# <xbar.var>string(VAR_TASK_ID=""): Original task ID. Clear it to stop polling.</xbar.var>
# <xbar.var>string(VAR_PROMPT=""): Prompt for an optional explicit generation.</xbar.var>
# <xbar.var>string(VAR_MODEL=""): Public model ID for an optional explicit generation.</xbar.var>

PRODUCT = {'title': 'ACE Music', 'description': 'Follow an existing ACE Music task and play completed tracks.', 'image': 'https://cdn.acedata.cloud/acemusic-icon-52deddfc87b9.png', 'guide': 'https://docs.acedata.cloud/en/mcp/acemusic', 'keychain': 'ACE Music xbar', 'operation': 'submit', 'submit': '/acemusic/audios', 'lookup': '/acemusic/tasks'}

import base64
import getpass
import json
import os
import subprocess
import sys
from pathlib import Path
from urllib.error import HTTPError, URLError
from urllib.parse import urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener


APPLICATIONS = 'https://platform.acedata.cloud/console/applications?utm_source=xbar&utm_medium=referral&utm_campaign=evergreen'


class NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None


def keychain_token():
    lookup = subprocess.run(
        ['/usr/bin/security', 'find-generic-password', '-s', PRODUCT['keychain'], '-a', getpass.getuser(), '-w'],
        capture_output=True, text=True, timeout=10,
    )
    return lookup.stdout.strip() if lookup.returncode == 0 else ''


def request(path, body, token):
    outbound = Request(
        'https://api.acedata.cloud' + path,
        data=json.dumps(body).encode(),
        headers={'Authorization': f'Bearer {token}', 'Content-Type': 'application/json'},
    )
    with build_opener(NoRedirect()).open(outbound, timeout=15) as result:
        data = json.load(result)
    if not isinstance(data, dict):
        raise ValueError('Unexpected response shape')
    return data


def display_text(value):
    chars = ''.join(c if c.isprintable() else ' ' for c in str(value))
    return ' '.join(chars.replace('|', '·').split())[:110]


def https_link(url):
    if not isinstance(url, str) or any(c.isspace() or not c.isprintable() or c in "\"'|\\" for c in url):
        return None
    try:
        parsed = urlsplit(url)
    except ValueError:
        return None
    return url if parsed.scheme == 'https' and parsed.hostname and not parsed.username and not parsed.password else None


def task_menu(task_id, token):
    record = request(PRODUCT['lookup'], {'action': 'retrieve', 'id': task_id}, token)
    result = record.get('response') or {}
    if record.get('id') != task_id or not isinstance(result, dict) or result.get('task_id') not in (None, task_id):
        return 'Lookup failed', ['The response did not match the requested task.']
    rows = result.get('data')
    rows = [item for item in rows if isinstance(item, dict)] if isinstance(rows, list) else []
    state = result.get('status') or result.get('state') or record.get('status') or record.get('state')
    if not state:
        states = {row.get('status') or row.get('state') for row in rows} - {None}
        if result.get('success') is False or result.get('error'):
            state = 'failed'
        elif len(states) == 1:
            state = states.pop()
        elif record.get('finished_at') or result.get('finished_at') or result.get('success') is True:
            state = 'completed'
        else:
            state = 'pending'
    state = str(state).strip().lower()
    status = display_text(state).replace('_', ' ').capitalize()
    if state not in ('complete', 'completed', 'success', 'succeeded', 'succeed', 'partial_failed'):
        return status, ['Check this same task again after it completes.']
    items = []
    for i, row in enumerate(rows, start=1):
        url = https_link(row.get('audio_url'))
        track_status = str(row.get('status') or row.get('state') or '').strip().lower()
        if url and track_status not in ('failed', 'error', 'pending', 'running', 'cancelled', 'canceled'):
            label = display_text(row.get('title') or f'track {i}')
            items.append(f'Play {label} | href={url} emojize=false ansi=false')
    return status, items or ['No completed track is available yet.']


def action_item(label, operation, payload):
    command = str(Path(__file__).resolve())
    if any(c in command for c in '|\r\n'):
        return 'Move this plugin to a path without pipe or newline characters.'
    packed = base64.urlsafe_b64encode(json.dumps(payload).encode()).decode().rstrip('=')
    return f'{label} | shell={json.dumps(command, ensure_ascii=False)} param1={operation} param2={packed} terminal=true'


def print_action_result(operation, encoded):
    padded = encoded + '=' * (-len(encoded) % 4)
    payload = json.loads(base64.urlsafe_b64decode(padded)) if encoded else {}
    if not isinstance(payload, dict) or operation != PRODUCT['operation']:
        raise ValueError('Choose this product’s action from its menu.')
    if operation == 'search':
        query = payload.get('query')
        if not isinstance(query, str) or not query.strip():
            raise ValueError('Set a search query in the plugin preferences.')
        body = {'query': query.strip(), 'type': 'search', 'number': 8}
    else:
        prompt, model = payload.get('prompt'), payload.get('model')
        if not all(isinstance(value, str) and value.strip() for value in (prompt, model)):
            raise ValueError('Set both the prompt and the model in the plugin preferences.')
        body = {'action': 'generate', 'prompt': prompt.strip(), 'model': model.strip(), 'async': True}
    token = keychain_token()
    if not token:
        raise ValueError(f'Add the {PRODUCT["keychain"]} item in Keychain Access.')
    result = request(PRODUCT['submit'], body, token)
    if operation == 'search':
        organic = result.get('organic')
        rows = [item for item in organic if isinstance(item, dict)] if isinstance(organic, list) else []
        links = [(item, https_link(item.get('link') or item.get('url'))) for item in rows[:8]]
        visible = [f'{display_text(item.get("title") or "Search result")}\n{url}' for item, url in links if url]
        print('\n'.join(visible) if visible else 'No HTTPS organic results were returned.')
    else:
        task_id = result.get('task_id')
        if not isinstance(task_id, str) or not task_id.strip():
            raise LookupError('No task ID was returned. Check the application history before retrying.')
        print('Paste this task ID into the plugin preferences to monitor the same task: ' + display_text(task_id))


def menu():
    items = []
    if PRODUCT['operation'] == 'search':
        query = os.environ.get('VAR_QUERY', '').strip()
        status = 'Ready' if query else 'Set up'
        items = [action_item('Run Google Search (uses Credits)', 'search', {'query': query})] if query else ['Set a query in the plugin preferences.']
    else:
        task_id = os.environ.get('VAR_TASK_ID', '').strip()
        status, items = 'Set up', ['Set the original task ID in the plugin preferences.']
        if task_id:
            token = keychain_token()
            if token:
                status, items = task_menu(task_id, token)
            else:
                items = [f'Add the {PRODUCT["keychain"]} item in Keychain Access.']
        prompt = os.environ.get('VAR_PROMPT', '').strip()
        model = os.environ.get('VAR_MODEL', '').strip()
        if prompt and model:
            items.append(action_item(f'Submit one {PRODUCT["title"]} generation (uses Credits)', 'submit', {'prompt': prompt, 'model': model}))
    return status, items


def main():
    if len(sys.argv) > 1:
        try:
            if len(sys.argv) != 3:
                raise ValueError('Open this action from the xbar menu.')
            print_action_result(*sys.argv[1:])
        except HTTPError as exc:
            print(f'Request returned HTTP {exc.code}. Check the application history before retrying.')
            raise SystemExit(1)
        except (URLError, TimeoutError, OSError, subprocess.SubprocessError, ValueError, LookupError) as exc:
            if isinstance(exc, (ValueError, LookupError)):
                print(display_text(exc))
            else:
                print('Request unconfirmed. Check the application history before retrying.')
            raise SystemExit(1)
        return
    try:
        status, items = menu()
    except HTTPError as exc:
        status, items = 'Lookup failed', [f'Task lookup returned HTTP {exc.code}. Refresh to query the same ID.']
    except (URLError, TimeoutError, OSError, subprocess.SubprocessError, ValueError):
        status, items = 'Lookup failed', ['Check the application key and refresh to query the same ID.']
    print(f'{PRODUCT["title"]} · {status}\n---')
    for item in items:
        print(item)
    print('---')
    print('Get an application key | href=' + APPLICATIONS)
    print('Product guide | href=' + PRODUCT['guide'])
    print('Refresh now | refresh=true')


if __name__ == '__main__':
    main()
