#!/usr/bin/env python3
# <xbar.title>Taskade Tasks</xbar.title>
# <xbar.version>v1.0</xbar.version>
# <xbar.author>John Xie</xbar.author>
# <xbar.author.github>johnxie</xbar.author.github>
# <xbar.desc>Shows the open tasks of one Taskade project in your menu bar. Click a task to open the project.</xbar.desc>
# <xbar.image>https://raw.githubusercontent.com/johnxie/xbar-plugins/add-taskade-plugin/.images/taskade.png</xbar.image>
# <xbar.dependencies>python3</xbar.dependencies>
# <xbar.abouturl>https://www.taskade.com/docs</xbar.abouturl>
#
# <xbar.var>string(TASKADE_TOKEN=""): Personal access token (tskdp_...). Create one in Taskade under Settings > API.</xbar.var>
# <xbar.var>string(TASKADE_PROJECT_ID=""): Project id, the part after /d/ in the project URL. A full project URL also works.</xbar.var>
"""xbar / SwiftBar plugin for Taskade.

Reads the tasks of one project with the Taskade REST API v1
(GET /api/v1/projects/{projectId}/tasks) and lists the open ones.
The menu bar shows how many tasks are open.

The API allows about 40 requests per minute for each IP address. The plugin
makes one request per refresh, so keep the refresh at 1 minute or slower.

Standard library only.
"""

import json
import os
import urllib.error
import urllib.parse
import urllib.request

API = "https://www.taskade.com/api/v1"
APP = "https://www.taskade.com"
PAGE_SIZE = 1000
MAX_PAGES = 3
MAX_SHOWN = 30


class TaskadeError(Exception):
    pass


def clean(text):
    # "|" starts xbar params, and a leading "-" reads as a submenu marker.
    text = (text or "").replace("|", "¦").replace("\n", " ").strip()
    return text.lstrip("-").strip()


def project_id_from(value):
    value = value.strip()
    if "/d/" in value:
        value = value.split("/d/", 1)[1]
    return value.split("/")[0].split("?")[0].split("#")[0]


def fetch_tasks(token, project_id):
    """Returns the rows and True when all rows were read."""
    tasks = []
    after = None
    for _ in range(MAX_PAGES):
        query = {"limit": PAGE_SIZE}
        if after:
            query["after"] = after
        url = "%s/projects/%s/tasks?%s" % (
            API,
            urllib.parse.quote(project_id, safe=""),
            urllib.parse.urlencode(query),
        )
        req = urllib.request.Request(
            url,
            headers={
                "Authorization": "Bearer " + token,
                "Accept": "application/json",
                "User-Agent": "xbar-taskade/1.0",
            },
        )
        try:
            with urllib.request.urlopen(req, timeout=20) as resp:
                data = json.loads(resp.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            if e.code == 401:
                raise TaskadeError("The token was refused (HTTP 401)")
            if e.code in (403, 404):
                raise TaskadeError("Project not found (HTTP %d)" % e.code)
            if e.code == 429:
                raise TaskadeError("Rate limit reached, try again later (HTTP 429)")
            raise TaskadeError("HTTP %d" % e.code)
        except (urllib.error.URLError, OSError) as e:
            raise TaskadeError("Network error: %s" % getattr(e, "reason", e))
        except ValueError:
            raise TaskadeError("The API sent a reply that is not JSON")
        tasks.extend(data.get("items") or [])
        after = data.get("nextCursor")
        if not data.get("hasMore") or not after:
            return tasks, True
    return tasks, False


def open_tasks(tasks):
    """Open tasks with their depth. The first item is the project root."""
    if not tasks:
        return "", []
    root = tasks[0]
    depth = {root["id"]: 0}
    rows = []
    for task in tasks[1:]:
        level = depth.get(task.get("parentId"), 0) + 1
        depth[task["id"]] = level
        text = clean(task.get("text"))
        if text and not task.get("completed"):
            rows.append((level, text))
    return clean(root.get("text")), rows


def main():
    token = os.environ.get("TASKADE_TOKEN", "").strip()
    project_id = project_id_from(os.environ.get("TASKADE_PROJECT_ID", ""))

    if not token or not project_id:
        print("Taskade ?")
        print("---")
        if not token:
            print("Set TASKADE_TOKEN in the plugin settings")
            print("Create a token | href=%s/settings/api" % APP)
        if not project_id:
            print("Set TASKADE_PROJECT_ID in the plugin settings")
            print("Use the part after /d/ in the project URL | size=11")
        return

    project_url = "%s/d/%s" % (APP, urllib.parse.quote(project_id, safe=""))
    try:
        tasks, complete = fetch_tasks(token, project_id)
    except TaskadeError as e:
        print("Taskade !")
        print("---")
        print(clean(str(e)))
        print("Open project | href=" + project_url)
        print("Refresh | refresh=true")
        return

    name, rows = open_tasks(tasks)
    print("☐ %d%s" % (len(rows), "" if complete else "+"))
    print("---")
    print("%s | href=%s" % (name or "Taskade project", project_url))
    print("---")
    if not complete:
        print("Only the first %d rows were read | size=11" % (PAGE_SIZE * MAX_PAGES))
    elif not rows:
        print("No open tasks")
    for level, text in rows[:MAX_SHOWN]:
        indent = "    " * (level - 1)
        print("%s%s | href=%s trim=false length=60" % (indent, text, project_url))
    if len(rows) > MAX_SHOWN:
        print("%d more in Taskade | href=%s" % (len(rows) - MAX_SHOWN, project_url))
    print("---")
    print("Refresh | refresh=true")


if __name__ == "__main__":
    main()
