"""Todo list: aivrelon sends events as lines of JSON, this script answers with actions."""
import json
import re
import sys

fixme = True


def send(**action):
    print(json.dumps(action), flush=True)


def panel(event, show=False):
    words = "TODO|FIXME" if fixme else "TODO"
    rows = []
    for number, line in enumerate(event.get("text", "").split("\n"), start=1):
        found = re.search(rf"\b({words})\b:?\s*(.*)", line)
        if found:
            rows.append({"id": str(number), "text": f"{number}: {found.group(2).strip() or found.group(1)}"})
    count = len(rows)
    send(do="panel", title="Todo list", show=show, items=[
        {"type": "text", "style": "title", "text": event.get("file", "No file")},
        {"type": "text", "style": "muted", "text": f"{count} note" + ("" if count == 1 else "s")},
        {"type": "list", "id": "notes", "rows": rows[:500]},
        {"type": "switch", "id": "fixme", "label": "Include FIXME", "on": fixme},
    ])


for line in sys.stdin:
    event = json.loads(line)
    kind = event["event"]
    if kind == "panel" and event["control"] == "notes":
        send(do="open", file=event["file"], line=int(event["value"]))
    else:
        if kind == "panel" and event["control"] == "fixme":
            fixme = event["value"]
        panel(event, show=kind == "command")
    # Every event ends with "done", then aivrelon sends the next one.
    send(do="done")
