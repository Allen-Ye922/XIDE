#!/usr/bin/env python3
"""A language server for XIDE's tests, which knows a toy language.

In a .toy file `class NAME' and `def NAME' define a name, every other
word uses one, and `#' begins a comment.  The word oops is an error, hmm
a warning.  Like most servers it tells by itself what is wrong, a moment
after a file was opened or changed, and that nothing is as soon as one is
closed.  How else it is to behave is in the JSON file $XIDE_MOCK_LSP,
read anew with each message:
  {"late": {METHOD: SECONDS}}  answers METHOD only after that long
  {"fails": {METHOD: TIMES}}   turns METHOD down that often: the code has changed
  {"asleep": SECONDS}          reads nothing for that long (once)
  {"once": true}               a file that is closed and opened again is told of
                               once, not twice, as by gopls
  {"silent": true}             does not tell when nothing is wrong in a file, as
                               those for Lua and Haskell, unless something was
  {"pull": true}               waits to be asked what is wrong (from the start)
  {"saved": true}              finds errors only once a file is saved, like
                               rust-analyzer's cargo check
  {"busy": "Indexing"}         is at work on that for as long as it is there
What it hears goes to $XIDE_MOCK_LSP.log, a line of JSON for each message.
"""
import json
import os
import re
import sys
import threading
import time
from urllib.parse import quote, unquote

HOW = os.environ["XIDE_MOCK_LSP"]
lock = threading.Lock()
root = None
texts, last, saved = {}, {}, set()      # by file: as opened, as last told, heard of saving


def how(key, default=None):
    try:
        with open(HOW) as f:
            return json.load(f).get(key, default)
    except (OSError, ValueError):
        return default


def no_more(key, value=None):
    """What was to happen once has happened."""
    with open(HOW) as f:
        all_ = json.load(f)
    if value:
        all_[key] = value
    else:
        all_.pop(key, None)
    with open(HOW + ".new", "w") as f:
        json.dump(all_, f)
    os.replace(HOW + ".new", HOW)


def send(**m):
    b = json.dumps({"jsonrpc": "2.0", **m}).encode()
    with lock:
        sys.stdout.buffer.write(b"Content-Length: %d\r\n\r\n" % len(b) + b)
        sys.stdout.buffer.flush()


def path(uri):
    return unquote(uri[7:])


def lines(file):
    if file not in texts:
        with open(file, encoding="utf-8") as f:
            return f.read().split("\n")
    return texts[file].split("\n")


def span(line, n, m):
    """The range of the match M in LINE, line N, in units of UTF-16."""
    at = [{"line": n, "character": len(line[:i].encode("utf-16-le")) // 2} for i in m.span()]
    return {"start": at[0], "end": at[1]}


def words():
    """Each name in the project: itself, where it is, whether it is defined there, in which class."""
    for d, dirs, names in os.walk(root):
        dirs[:] = sorted(x for x in dirs if not x.startswith("."))
        # (Emacs puts a link .#NAME beside a file that is being changed)
        for file in (os.path.join(d, x) for x in sorted(names) if x.endswith(".toy") and not x.startswith(".")):
            of = ""
            for n, line in enumerate(lines(file)):
                if line[:1].strip():
                    of = ""
                for m in re.finditer(r"(class |def )?(\b\w+)", line.split("#")[0]):
                    place = {"uri": "file://" + quote(file), "range": span(line, n, re.compile(re.escape(m[2])).search(line, m.start(2)))}
                    yield m[2], place, bool(m[1]), of
                    if m[1] == "class ":
                        of = m[2]


def wrong(file):
    found = []
    for n, line in enumerate(lines(file)):
        for m in re.finditer(r"\b(oops|hmm)\b", line.split("#")[0]):
            if m[1] == "hmm" or file in saved or not how("saved"):
                found.append({"range": span(line, n, m), "severity": 1 if m[1] == "oops" else 2,
                              "source": "toy", "code": 7, "message": m[1] + " is no word"})
    return found


def tell(file, found, **more):
    if not how("pull"):
        last[file] = found
        send(method="textDocument/publishDiagnostics", params={"uri": "file://" + quote(file), "diagnostics": found, **more})


def look(file):
    def now():
        if file in texts and not (how("silent") and last.get(file, []) == wrong(file)):
            tell(file, wrong(file))
    threading.Timer(0.15, now).start()


def name_at(p):
    file, at = path(p["textDocument"]["uri"]), p["position"]
    for name, place, *_ in words():
        if path(place["uri"]) == file and place["range"]["start"] == at:
            return name


def answer(method, p):
    global root
    if method == "initialize":
        root = path(p["rootUri"]).rstrip("/")
        return {"serverInfo": {"name": "toy-server", "version": "1"}, "capabilities": {
            "textDocumentSync": {"openClose": True, "change": 1, "save": bool(how("saved"))},
            "definitionProvider": True, "referencesProvider": True, "workspaceSymbolProvider": True,
            **({"diagnosticProvider": {"interFileDependencies": False, "workspaceDiagnostics": False}} if how("pull") else {})}}
    if method == "workspace/symbol":
        return [{"name": name, "kind": 12, "containerName": of, "location": place}
                for name, place, defines, of in words() if defines and p["query"].lower() in name.lower()]
    if method in ("textDocument/definition", "textDocument/references"):
        name, all_ = name_at(p), method.endswith("references")
        return [place for it, place, defines, _ in words() if it == name and (all_ or defines)]
    if method == "textDocument/diagnostic":
        return {"kind": "full", "items": wrong(path(p["textDocument"]["uri"]))}
    return None


def hear(m):
    method, p, id_ = m["method"], m.get("params") or {}, m.get("id")
    file = path(p["textDocument"]["uri"]) if "textDocument" in p else None
    if method == "textDocument/didOpen":
        texts[file] = p["textDocument"]["text"]
        look(file)
    elif method == "textDocument/didChange":
        texts[file] = p["contentChanges"][-1]["text"]
        look(file)
    elif method == "textDocument/didSave":
        saved.add(file)
        look(file)
    elif method == "textDocument/didClose":
        texts.pop(file, None)
        if not (how("once") or how("silent") and not last.get(file)):
            tell(file, [])
    elif method == "exit":
        os._exit(0)
    elif id_ is not None:
        fails = how("fails", {})
        if fails.get(method):
            no_more("fails", {**fails, method: fails[method] - 1})
            send(id=id_, error={"code": -32801, "message": "content modified"})
        elif method.startswith("$/"):
            send(id=id_, error={"code": -32601, "message": "no such method"})
        else:
            threading.Timer(how("late", {}).get(method, 0), lambda: send(id=id_, result=answer(method, p))).start()


def progress():
    """Say what it is at, and when that is over."""
    at = None
    while True:
        now = how("busy")
        if root and now != at:
            send(method="$/progress", params={"token": "toy", "value": {"kind": "begin", "title": now} if now else {"kind": "end"}})
            at = now
        time.sleep(0.03)


threading.Thread(target=progress, daemon=True).start()
with open(HOW + ".log", "a", buffering=1) as log:
    while True:
        size = 0
        for header in iter(sys.stdin.buffer.readline, b"\r\n"):
            if not header:
                sys.exit()
            if header.lower().startswith(b"content-length:"):
                size = int(header.split(b":")[1])
        message = json.loads(sys.stdin.buffer.read(size))
        log.write(json.dumps(message, ensure_ascii=False) + "\n")
        if "method" in message:
            hear(message)
        sleep = how("asleep")
        if sleep:
            no_more("asleep")
            time.sleep(sleep)
