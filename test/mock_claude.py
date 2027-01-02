#!/usr/bin/env python3
"""A stand-in for the Claude Code CLI, speaking its stream-json protocol.

Scenario per user message: stream "Feature: fix return value", call Edit on
hello.py (return 1 -> return 2), ask for permission unless the mode accepts
edits, then answer.  "chat:" messages just get a text reply that says which
turn of the session it is (so --resume can be checked).  Side
questions say which session they were forked from (--fork-session).
Messages starting with "/" are slash commands, as in the real CLI: no reply.
"net:" messages fail the way Claude Code 2.1 does when the API cannot be
reached ("oldnet:": as older versions did), and so does the first message
of a session when $XIDE_MOCK_NET_FAIL is set; "stall:" ones start a reply,
then go silent.  The prompt XIDE sends once the network is back gets a
reply that says which turn it is.  Every invocation's arguments are
appended to $XIDE_MOCK_CLAUDE_LOG.  "two:" messages call two tools side by
side, both asking for permission; "ticks:" ones run a command that writes
to ticks.txt until SIGTERM or SIGHUP ends it and the CLI, as in the real
one (which gives its commands a session of their own).  "write:PATH PATH..." writes
one file after the other: the modes that accept edits still ask, and say
why, about a file outside the project and one like a git hook, as Claude
Code 2.1.358 does.  "ask:JSON" asks you questions with options
(AskUserQuestion) in every mode, as Claude Code 2.1.358 does: JSON is the
list of questions, or a list of such lists, one per call.  The session
named in $XIDE_MOCK_GONE does not exist any more.

While there is a file $XIDE_MOCK_LIMIT your plan is used up, and every
message is refused, as Claude Code 2.1.358 does.  It says when the limit is
reset, which one it is, and for what models, if not for all: "1798849358
seven_day_opus opus"; with "-" Claude Code does not know when.
$XIDE_MOCK_OLD: an older one, which has only its words for it.

"plan:TEXT" hands in TEXT as its plan, with ExitPlanMode, as Claude Code
2.1.358 does in plan mode.  Approved, it goes on in the mode that comes
with the answer, else in "default", says so (a "status" event), and
writes plan.txt.  What you say to a plan that you do not approve becomes
a line of the next one; if you say nothing, the turn ends.

"sh:COMMAND" runs COMMAND in the project, as Bash; while there is a file
$XIDE_MOCK_HOLD, it thinks about it.  What XIDE itself has to say, in
brackets ahead of your words, is appended to $XIDE_MOCK_CLAUDE_LOG.news.
To the report of a check that failed it does as to $XIDE_MOCK_REPORT, if
there is such a thing.

"bg:KIND:NAME..." starts work in the background, KIND "agent" (a
subagent) or "command", and ends the turn; each ends once there is a file
NAME.  "agent:NAME?" wants to run "make NAME" before that, and asks.  As
with Claude Code 2.1.358 the model hears of each end and begins a turn by
itself, and with $CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS it says when that
will not happen any more ("idle"), commands aside.  Its input closed, a
subagent cannot ask any more.  $XIDE_MOCK_OLD: an older one, which says
no such thing.  Changes of mode, model and effort that come over the
input are appended to $XIDE_MOCK_CLAUDE_LOG.control; it refuses the mode
$XIDE_MOCK_NO_MODE.  $XIDE_MOCK_HEARD is a command that the model wants
to run (only so much: it does not) whenever it hears of an end.

An MCP server of type "sdk" in --mcp-config (a lead's tools) is met as
Claude Code 2.1.358 meets it: at start, initialize, the initialized
notification and tools/list go out as mcp_message control requests (the
answers and the tool names are appended to $XIDE_MOCK_CLAUDE_LOG.mcp).
"mcp:TOOL {json}" calls that tool: a tool not in --allowedTools asks
for permission first, then tools/call goes out and its text comes back
as the tool's result.
"""
import json, os, queue, re, signal, subprocess, sys, threading, time, uuid

args = sys.argv[1:]
log = os.environ.get("XIDE_MOCK_CLAUDE_LOG", "/dev/null")
with open(log, "a") as f:
    f.write(json.dumps(args) + "\n")

if args[:2] == ["auth", "status"]:
    print(json.dumps({"loggedIn": True, "authMethod": "claude.ai", "subscriptionType": "pro"}))
    sys.exit(0)

def opt(name):
    return args[args.index(name) + 1] if name in args else None

# One-shot architecture drawing (`-p --output-format json`, prompt on stdin).
# The first answer has a wrong path, so XIDE sends it back once.
if opt("--output-format") == "json":
    prompt = sys.stdin.read()
    fixed = "--resume" in args
    util = ["src"] if fixed else ["src", "lib/missing.py"]
    graph = {"summary": "A tiny demo: a script and a helper library.",
             "groups": [{"id": "app", "label": "App", "components": [
                            {"id": "entry", "label": "Entry point", "desc": "computes the answer",
                             "paths": ["./hello.py"]}]},
                        {"id": "lib", "label": "Library", "components": [
                            {"id": "util", "label": "Utilities", "desc": "helpers", "paths": util},
                            {"id": "ghost", "label": "Ghost", "desc": "not there", "paths": ["nowhere/"]}]}],
             "edges": [{"from": "entry", "to": "util", "label": "uses"},
                       {"from": "util", "to": "ghost", "label": "calls"}]}
    ok = "XIDE-ARCH" in prompt or fixed
    print(json.dumps({"type": "result", "subtype": "success", "is_error": not ok,
                      "result": ("Here it is:\n```json\n" + json.dumps(graph, indent=1) + "\n```") if ok else "no prompt",
                      "total_cost_usd": 0.25, "session_id": opt("--resume") or "arch-1"}))
    sys.exit(0)

forked_from = opt("--resume") if "--fork-session" in args else None
session = (None if forked_from else opt("--resume")) or str(uuid.uuid4())
mode = opt("--permission-mode") or "default"
# one file per session: several mock CLIs run in parallel
state_file = log + ".turns." + session
turns = {session: json.load(open(state_file))} if os.path.exists(state_file) else {}

def out(o):
    sys.stdout.write(json.dumps(o) + "\n"); sys.stdout.flush()

if opt("--resume") and opt("--resume") == os.environ.get("XIDE_MOCK_GONE"):
    out({"type": "result", "subtype": "error_during_execution", "is_error": True, "num_turns": 0,
         "session_id": opt("--resume"), "usage": {"input_tokens": 0, "output_tokens": 0},
         "errors": ["No conversation found with session ID: " + opt("--resume")],
         "startup_failure_reason": "resume_target_not_found"})
    sys.exit(1)

def text_message(*texts):
    """One assistant message with a text block per TEXTS item."""
    out({"type": "stream_event", "event": {"type": "message_start", "message": {
        "model": "mock", "usage": {"input_tokens": 3, "cache_creation_input_tokens": 4000,
                                   "cache_read_input_tokens": 1000}}}})
    for i, text in enumerate(texts):
        out({"type": "stream_event", "event": {"type": "content_block_start", "index": i,
                                                "content_block": {"type": "text", "text": ""}}})
        for piece in [text[:10], text[10:]]:
            out({"type": "stream_event", "event": {"type": "content_block_delta", "index": i,
                                                    "delta": {"type": "text_delta", "text": piece}}})
    out({"type": "assistant", "message": {"content": [{"type": "text", "text": t} for t in texts]},
         "session_id": session})

def network_failure(old=False):
    """What Claude Code says when it gave up reaching the API: it retried,
    a reply had started to stream, then a synthetic message and an error
    result (seen with Claude Code 2.1.355, the network off)."""
    for n in (1, 2):
        out({"type": "system", "subtype": "api_retry", "attempt": n, "max_retries": 2,
             "retry_delay_ms": 500, "error_status": None, "error": "unknown", "session_id": session})
    out({"type": "stream_event", "event": {"type": "content_block_delta", "index": 0,
                                            "delta": {"type": "text_delta",
                                                      "text": "Let me look at how the client uploads fi"}}})
    text = "API Error: Connection error." if old else \
        "API Error: Can't reach the API server \u2014 check your internet or DNS (ENOTFOUND)"
    ev = {"type": "assistant", "message": {"model": "<synthetic>", "role": "assistant",
                                           "content": [{"type": "text", "text": text}]},
          "session_id": session, "error": "server_error", "is_api_error_message": True}
    res = {"type": "result", "subtype": "success", "is_error": True, "session_id": session,
           "result": text, "usage": {"input_tokens": 0, "output_tokens": 0}}
    if not old:
        ev.update({"api_error": "connection_failed",
                   "api_error_params": {"connection": "network", "connection_code": "ENOTFOUND"}})
        res.update({"terminal_reason": "api_error", "api_error": "connection_failed",
                    "api_error_status": None})
    out(ev)
    out(res)

def limit_reached(reset, kind, *_):
    """What Claude Code 2.1.358 says at a usage limit of your plan: an event
    that has the time, a synthetic message and an error result.  It says so at
    once, and tries nothing again."""
    text = "You've hit your " + {"five_hour": "5-hour", "seven_day": "weekly", "seven_day_opus": "Opus"}[kind] + " limit"
    info = {"status": "rejected", "rateLimitType": kind, "isUsingOverage": False}
    if reset != "-":
        info["resetsAt"] = int(reset)
        text += " \u00b7 resets " + time.strftime("%I:%M%p", time.localtime(int(reset))).lower()
    w = {"utilization": 1, "status": "rejected", **({"resetsAt": int(reset)} if reset != "-" else {})}
    info["unifiedWindows"] = {"five_hour": {"utilization": 0.42, "resetsAt": 4102444800, "status": "allowed"},
                              "seven_day": {"utilization": 0.1, "resetsAt": 4102444800, "status": "allowed"}, kind: w}
    out({"type": "rate_limit_event", "rate_limit_info": info, "session_id": session})
    out({"type": "assistant", "message": {"model": "<synthetic>", "role": "assistant",
                                          "content": [{"type": "text", "text": text}]},
         "session_id": session, "error": "rate_limit", "is_api_error_message": True})
    res = {"type": "result", "subtype": "success", "is_error": True, "session_id": session, "api_error_status": 429,
           "result": text, "usage": {"input_tokens": 0, "output_tokens": 0}}
    if not os.environ.get("XIDE_MOCK_OLD"):
        res.update({"api_error_type": "rate_limit_error", "api_error": "usage_limit_reached"})
    out(res)

def limit():
    """The words of $XIDE_MOCK_LIMIT, where there is one and it is for this model."""
    try:
        words = open(os.environ["XIDE_MOCK_LIMIT"]).read().split()
    except (KeyError, FileNotFoundError):
        return None
    return words if len(words) < 3 or words[2] in model else None

pending = []   # messages that came while an answer to a control request was awaited
lines = queue.Queue()

def listen():
    for line in sys.stdin:
        lines.put(line)
    lines.put("")

threading.Thread(target=listen, daemon=True).start()

def readline(wait=None):
    """The next line of the input, "" at its end, None if none comes in WAIT seconds."""
    try:
        line = lines.get(timeout=wait)
    except queue.Empty:
        return None
    if not line:
        lines.put("")   # it stays closed
    return line

model = {"opus": "claude-opus-5-6", "haiku": "claude-haiku-5-5"}.get(opt("--model"), "claude-sonnet-5-6")

def told(m):
    """Do what the control request M says, if it is one."""
    global mode, model
    if m.get("type") != "control_request":
        return False
    r = m["request"]
    with open(log + ".control", "a") as f:
        f.write(json.dumps(r) + "\n")
    if r.get("mode", "-") == os.environ.get("XIDE_MOCK_NO_MODE"):
        out({"type": "control_response", "response": {"subtype": "error", "request_id": m["request_id"], "error": "Cannot set permission mode"}})
        return True
    was, mode, model = mode, r.get("mode", mode), r.get("model", model)
    out({"type": "control_response", "response": {"subtype": "success", "request_id": m["request_id"], "response": {}}})
    if mode != was:
        out({"type": "system", "subtype": "status", "permissionMode": mode, "session_id": session})
    return True

def read_msg():
    if pending:
        return pending.pop(0)
    while True:
        line = readline()
        if not line.strip():
            return None
        m = json.loads(line)
        if not told(m):
            return m

# ---- what runs in the background ----

states = os.environ.get("CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS") == "1" and not os.environ.get("XIDE_MOCK_OLD")
tasks, ended = [], []   # dicts: id, kind, name, call, asks

def state(s):
    if states:
        out({"type": "system", "subtype": "session_state_changed", "state": s, "session_id": session})

def tasks_changed():
    out({"type": "system", "subtype": "background_tasks_changed", "session_id": session, "tasks": [
        {"task_id": t["id"], "task_type": "local_agent" if t["kind"] == "agent" else "local_bash",
         "description": t["name"]} for t in tasks]})

def task_event(t, what, **more):
    out({"type": "system", "subtype": "task_" + what, "task_id": t["id"], "tool_use_id": t["call"],
         "session_id": session, **more})

def start_task(kind, name):
    t = {"id": "task-" + uuid.uuid4().hex[:8], "kind": kind, "name": name.rstrip("?"), "asks": name.endswith("?")}
    t["call"] = "toolu_" + t["id"]
    agent = kind == "agent"
    out({"type": "assistant", "parent_tool_use_id": None, "message": {"content": [{
        "type": "tool_use", "id": t["call"], "name": "Agent" if agent else "Bash",
        "input": {"description": t["name"], "prompt": "look at it", "subagent_type": "general-purpose"} if agent
        else {"command": "make " + t["name"], "description": t["name"], "run_in_background": True}}]}})
    tasks.append(t)
    tasks_changed()
    task_event(t, "started", description=t["name"], is_backgrounded=True,
               task_type="local_agent" if agent else "local_bash")
    out({"type": "user", "parent_tool_use_id": None, "message": {"role": "user", "content": [{
        "type": "tool_result", "tool_use_id": t["call"],
        "content": [{"type": "text", "text": "Async agent launched successfully."}] if agent
        else "Command running in background with ID: %s. Output is being written to: /x.output." % t["id"]}]}})

def sub_event(t, kind, content):
    out({"type": kind, "parent_tool_use_id": t["call"], "agent_id": t["id"], "task_description": t["name"],
         "message": {"role": kind, "content": content}})

def go_on(t, closed):
    """Work on T for a moment."""
    use = "toolu_by_" + t["id"]
    if t["kind"] == "agent" and "told" not in t:
        t["told"] = True
        sub_event(t, "assistant", [{"type": "text", "text": "SUBAGENT TEXT"}])
        inp = {"command": "make " + t["name"], "description": "make it"}
        sub_event(t, "assistant", [{"type": "tool_use", "id": use, "name": "Bash", "input": inp}])
        task_event(t, "progress", description="Running make it", usage={"tool_uses": 1, "duration_ms": 1200})
        if t["asks"] and mode != "bypassPermissions":
            out({"type": "control_request", "request_id": "req-" + use, "request": {
                "subtype": "can_use_tool", "tool_name": "Bash", "input": inp, "tool_use_id": use, "agent_id": t["id"]}})
            return
        t["asks"] = False
    if t["asks"] and closed:
        t["asks"] = False
        sub_event(t, "user", [{"type": "tool_result", "tool_use_id": use, "is_error": True, "content": "Stream closed"}])
    if not t["asks"] and os.path.exists(os.path.join(os.getcwd(), t["name"])):
        tasks.remove(t)
        ended.append(t)
        agent = t["kind"] == "agent"
        task_event(t, "notification", status="completed",
                   summary="REPORT" if agent else 'Background command "%s" completed (exit code 0)' % t["name"],
                   **({"summary_is_report": True, "usage": {"tool_uses": 3, "duration_ms": 41000}} if agent else {}))
        tasks_changed()

def answer_to(m):
    """M answers what a subagent asked: it goes on."""
    rid = m["response"]["request_id"]
    for t in tasks:
        use = "toolu_by_" + t["id"]
        if rid == "req-" + use:
            ok = m["response"]["response"]["behavior"] == "allow"
            t["asks"] = False
            if ok:
                open(os.path.join(os.getcwd(), "made-" + t["name"]), "w").close()
            sub_event(t, "user", [{"type": "tool_result", "tool_use_id": use, "is_error": not ok,
                                   "content": "made" if ok else m["response"]["response"].get("message", "")}])

def next_message():
    """The next message of the user, or what the model hears of the background."""
    closed = False
    while True:
        if pending:
            m = pending.pop(0)
            if m.get("type") == "control_response":
                answer_to(m)
                continue
            return m
        if ended:
            names = [t["name"] for t in ended]
            ended.clear()
            return {"heard": names}
        if closed and not tasks:
            return None
        line = "" if closed else readline(0.02 if tasks else None)
        if line == "":
            closed = True
            time.sleep(0.02)
        elif line and line.strip():
            m = json.loads(line)
            if not told(m):
                pending.append(m)
        for t in list(tasks):
            go_on(t, closed)

def control(request):
    """Send a control request; return the response it gets."""
    rid = "ctl-" + uuid.uuid4().hex[:8]
    out({"type": "control_request", "request_id": rid, "request": request})
    while True:
        line = readline()
        if not line:
            sys.exit(0)
        if not line.strip():
            continue
        m = json.loads(line)
        if m.get("type") == "control_response" and m["response"].get("request_id") == rid:
            return m["response"]["response"]
        pending.append(m)

servers = json.loads(opt("--mcp-config") or "{}").get("mcpServers", {})
mcp = next((n for n, c in servers.items() if c.get("type") == "sdk"), None)
mcp_ids = iter(range(1000))

def mcp_call(method, params=None, notify=False):
    msg = {"jsonrpc": "2.0", "method": method}
    if params is not None:
        msg["params"] = params
    if not notify:
        msg["id"] = next(mcp_ids)
    return control({"subtype": "mcp_message", "server_name": mcp, "message": msg})["mcp_response"]

if mcp:
    init = mcp_call("initialize", {"protocolVersion": "2025-11-25", "capabilities": {},
                                   "clientInfo": {"name": "mock-claude", "version": "0"}})
    ack = mcp_call("notifications/initialized", notify=True)
    tools = mcp_call("tools/list")["result"]["tools"]
    if log != "/dev/null":
        with open(log + ".mcp", "a") as f:
            f.write(json.dumps({"init": init, "ack": ack, "tools": [t["name"] for t in tools]}) + "\n")

def ask(name, inp, tid, why={}, do=lambda: {}):
    """Call tool NAME, asking XIDE for permission; True when allowed.
    Like the real CLI, bypassPermissions (XIDE's yolo) never asks, and
    acceptEdits asks about an edit only if there is a reason, WHY.
    DO does it, and says what it did: more of the event with the result."""
    out({"type": "assistant", "message": {"content": [
        {"type": "tool_use", "id": tid, "name": name, "input": inp}]}})
    if mode == "bypassPermissions" or (mode == "acceptEdits" and name == "Write" and not why):
        out({"type": "user", **do(), "message": {"role": "user", "content": [
            {"type": "tool_result", "tool_use_id": tid, "content": "ok"}]}})
        return True
    out({"type": "control_request", "request_id": "req-" + tid, "request": {
        "subtype": "can_use_tool", "tool_name": name, "input": inp, "tool_use_id": tid, **why}})
    while True:
        r = read_msg()
        if r is None:
            sys.exit(0)
        if r.get("type") == "control_response":
            ok = r["response"]["response"]["behavior"] == "allow"
            out({"type": "user", **(do() if ok else {}), "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": tid, "is_error": not ok,
                 "content": "ok" if ok else r["response"]["response"].get("message", "denied")}]}})
            return ok

def over():
    """The turn is over, and nothing makes the model go on by itself."""
    if not ended and not any(t["kind"] == "agent" for t in tasks):
        state("idle")

while True:
    msg = next_message()
    if msg is None:
        break
    if "heard" in msg:
        state("running")
        out({"type": "system", "subtype": "init", "session_id": session, "cwd": os.getcwd(), "model": model})
        if limit():
            limit_reached(*limit())
            over()
            continue
        text_message("Heard of %s." % " and ".join(msg["heard"]))
        if os.environ.get("XIDE_MOCK_HEARD"):
            ask("Bash", {"command": os.environ["XIDE_MOCK_HEARD"]}, "toolu_heard_" + uuid.uuid4().hex[:8])
        out({"type": "result", "subtype": "success", "is_error": False, "session_id": session,
             "origin": {"kind": "task-notification"}, "usage": {"input_tokens": 10, "output_tokens": 50}})
        over()
        continue
    if msg.get("type") != "user":
        continue
    content = msg["message"]["content"]
    if content.startswith("[XIDE: "):
        news, _, content = content.partition("]\n\n")
        with open(log + ".news", "a") as f:
            f.write(news + "]\n")
    if content.startswith("Report from your project's check") and os.environ.get("XIDE_MOCK_REPORT"):
        content = os.environ["XIDE_MOCK_REPORT"]
    turns[session] = turns.get(session, 0) + 1
    # in one go: a stop may end this at any moment, and the next one reads it
    with open(state_file + ".new", "w") as f:
        json.dump(turns[session], f)
    os.replace(state_file + ".new", state_file)
    state("running")
    out({"type": "system", "subtype": "init", "session_id": session, "cwd": os.getcwd(), "model": model})
    if limit():
        limit_reached(*limit())
        over()
        continue
    out({"type": "rate_limit_event", "rate_limit_info": {"status": "allowed", "unifiedWindows": {
        "five_hour": {"utilization": 0.42, "resetsAt": 4102444800, "status": "allowed"},
        "seven_day": {"utilization": 0.1, "resetsAt": 4102444800, "status": "allowed"}}}})
    if content.startswith("/"):
        # like the real CLI: a slash command (e.g. its own /btw), the model
        # never sees it and the turn ends with no reply
        pass
    elif content.startswith(("net:", "oldnet:")) or (os.environ.get("XIDE_MOCK_NET_FAIL")
                                                     and turns[session] == 1):
        network_failure(old=content.startswith("oldnet:"))
        over()
        continue
    elif content.startswith("bg:"):
        for item in content[3:].split():
            start_task(*item.split(":", 1))
        text_message("That is under way.")
    elif content.startswith("stall:"):
        # the reply starts, then nothing more comes: a dead connection
        out({"type": "stream_event", "event": {"type": "message_start", "message": {"model": "mock"}}})
        out({"type": "stream_event", "event": {"type": "content_block_delta", "index": 0,
                                                "delta": {"type": "text_delta", "text": "Starting"}}})
        time.sleep(600)
    elif content.startswith("two:"):
        ids = ["toolu_A", "toolu_B"]
        for t in ids:
            out({"type": "assistant", "message": {"content": [
                {"type": "tool_use", "id": t, "name": "WebFetch", "input": {"url": "https://%s.example" % t[-1]}}]}})
        for t in ids:
            out({"type": "control_request", "request_id": "req-" + t, "request": {
                "subtype": "can_use_tool", "tool_name": "WebFetch", "tool_use_id": t,
                "input": {"url": "https://%s.example" % t[-1], "limit": None}}})
        open_, said = {"req-" + t: t for t in ids}, []
        while open_:
            r = json.loads(readline() or sys.exit(0))
            if r.get("type") != "control_response":
                pending.append(r)
                continue
            t = open_.pop(r["response"]["request_id"])
            answer = r["response"]["response"]
            said.append("%s %s %s" % (t[-1], answer["behavior"], json.dumps(answer.get("updatedInput"))))
            out({"type": "user", "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": t, "content": "page", "is_error": answer["behavior"] != "allow"}]}})
        text_message("\n".join(said))
    elif content.startswith("ask:"):
        calls = json.loads(content[4:])
        calls = calls if isinstance(calls[0], list) else [calls]
        ids = {"toolu_q%d_%d" % (turns[session], i): qs for i, qs in enumerate(calls)}
        for t, qs in ids.items():
            out({"type": "assistant", "message": {"content": [
                {"type": "tool_use", "id": t, "name": "AskUserQuestion", "input": {"questions": qs}}]}})
        for t, qs in ids.items():
            out({"type": "control_request", "request_id": "req-" + t, "request": {
                "subtype": "can_use_tool", "tool_name": "AskUserQuestion", "display_name": "AskUserQuestion",
                "input": {"questions": qs}, "tool_use_id": t, "requires_user_interaction": True}})
        said = []
        for _ in calls:
            r = read_msg()
            while r and r.get("type") != "control_response":
                r = read_msg()
            if not r:
                sys.exit(0)
            t, answer = r["response"]["request_id"][4:], r["response"]["response"]
            if answer["behavior"] == "allow":
                got = answer["updatedInput"]
                assert got["questions"] == ids[t], got
                given = got.get("answers") or {}
                text = ("Your questions have been answered: %s. You can now continue with these answers in mind."
                        % ", ".join('"%s"="%s"' % kv for kv in given.items())) if given \
                    else "The user did not answer the questions."
                result = {"questions": ids[t], "answers": given}
                said.append(json.dumps(given, ensure_ascii=False))
            else:
                text = answer["message"]
                result = "Error: " + text
                said.append(text)
            out({"type": "user", "tool_use_result": result, "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": t, "content": text,
                 **({} if answer["behavior"] == "allow" else {"is_error": True})}]}})
        text_message("Got: " + " | ".join(said))
    elif content.startswith("plan:"):
        plan = content[5:].strip()
        for n in range(9):
            tid = "toolu_p%d_%d" % (turns[session], n)
            inp = {"plan": plan, "planFilePath": os.path.expanduser("~/.claude/plans/a-plan.md")}
            out({"type": "assistant", "message": {"content": [
                {"type": "tool_use", "id": tid, "name": "ExitPlanMode", "input": inp}]}})
            out({"type": "control_request", "request_id": "req-" + tid, "request": {
                "subtype": "can_use_tool", "tool_name": "ExitPlanMode", "display_name": "ExitPlanMode",
                "input": inp, "tool_use_id": tid, "requires_user_interaction": True}})
            r = read_msg()
            while r and r.get("type") != "control_response":
                r = read_msg()
            if not r:
                sys.exit(0)
            answer = r["response"]["response"]
            ok = answer["behavior"] == "allow"
            text = "User has approved your plan. You can now start coding." if ok else answer["message"]
            if ok:
                assert answer["updatedInput"] == inp, answer
                mode = next((p["mode"] for p in answer.get("updatedPermissions", []) if p["type"] == "setMode"), "default")
                out({"type": "system", "subtype": "status", "permissionMode": mode, "session_id": session})
            out({"type": "user", "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": tid, "content": text, **({} if ok else {"is_error": True})}]}})
            said = re.search(r"They say:\n\n(.*?)\n\nGo by that", text, re.S)
            if ok:
                path = os.path.join(os.getcwd(), "plan.txt")
                ask("Write", {"file_path": path, "content": plan + "\n"}, tid + "w",
                    do=lambda: open(path, "w").write(plan + "\n") and {})
                text_message("Done as planned.")
            elif said:
                plan += "\n- " + said.group(1)
                continue
            else:
                text_message("I wait for you.")
            break
    elif content.startswith("write:"):
        for i, name in enumerate(content[6:].split()):
            path, why = os.path.normpath(os.path.join(os.getcwd(), name)), {}
            if not path.startswith(os.getcwd() + os.sep):
                why = {"decision_reason": "Path is outside allowed working directories",
                       "decision_reason_type": "workingDir"}
            elif re.search(r"(^|/)(\.git/|\.claude/|\.bashrc$)", name):
                why = {"decision_reason": "Claude requested permissions to edit %s which is a sensitive file." % path,
                       "decision_reason_type": "safetyCheck"}
            def write():
                was = open(path).read() if os.path.exists(path) else None
                with open(path, "w") as f:
                    f.write("new\n")
                return {"tool_use_result": {"type": "create" if was is None else "update", "filePath": path, "content": "new\n",
                                            "structuredPatch": [], "originalFile": was, "userModified": False}}
            ask("Write", {"file_path": path, "content": "new\n"}, "toolu_w%d_%d" % (turns[session], i), why, write)
        text_message("All written.")
    elif content.startswith("sh:"):
        while os.path.exists(os.environ.get("XIDE_MOCK_HOLD", "")):
            time.sleep(0.01)
        def run():
            subprocess.run(["sh", "-c", content[3:]], stdin=subprocess.DEVNULL, capture_output=True)
            return {}
        ask("Bash", {"command": content[3:], "description": "as you said"}, "toolu_sh%d" % turns[session], {}, run)
        text_message("I ran it.")
    elif content.startswith("ticks:"):
        out({"type": "assistant", "message": {"content": [
            {"type": "tool_use", "id": "toolu_k", "name": "Bash", "input": {"command": "ticks"}}]}})
        running, told = [], []
        def end(*_):
            if not running:  # it has begun, but is not known here yet
                told.append(1)
                return
            os.killpg(running[0].pid, signal.SIGKILL)
            time.sleep(0.3)
            sys.exit(143)
        signal.signal(signal.SIGTERM, end)
        if hasattr(signal, "SIGHUP"): signal.signal(signal.SIGHUP, end)
        running.append(subprocess.Popen(["sh", "-c", "while :; do echo tick >> ticks.txt; sleep 0.05; done"],
                                        start_new_session=True))
        if told: end()
        while running[0].poll() is None:  # (a signal that the other thread gets would not end a wait)
            time.sleep(0.05)
    elif content.startswith(("The connection to the API was lost", "Your usage limit was reached")):
        text_message("Picked up where I left off (turn %d)" % turns[session])
    elif content.startswith("Side question (/btw)"):
        question = content.split("Question:\n", 1)[-1]
        if question.startswith("run: "):
            # it looks something up with a shell command first
            ask("Bash", {"command": question[5:], "description": "look it up"}, "toolu_s1")
        text_message("Side answer to %r (%s)" % (
            question, "fork of " + forked_from if forked_from else "fresh session"))
    elif content.startswith("You are the planner of the XIDE mission") or \
            content.startswith("Some items could not be built"):
        plan = {"contracts": "core.txt holds one word per line",
                "items": [{"id": "1", "title": "Core", "branch": "core", "scope": "core.txt",
                           "deps": [], "tier": "code", "task": "write core", "accept": "core.txt exists",
                           "test": ""},
                          {"id": "2", "title": "API on core", "branch": "api", "scope": "api.txt",
                           "deps": ["1"], "tier": "code", "task": "write api", "accept": "api.txt exists",
                           "test": ""},
                          {"id": "3", "title": "Docs", "branch": "docs", "scope": "NOTES.md",
                           "deps": [], "tier": "chore", "task": "write docs", "accept": "", "test": ""}]}
        text_message("Three items; the API waits for the core.\n\n```xide-plan\n%s\n```" % json.dumps(plan))
    elif content.startswith("You are a worker of the XIDE mission"):
        item = re.search(r"YOUR ITEM: (\S+)", content).group(1)
        if "BLOCK ME" in content:
            text_message("The contract is wrong.\nBLOCKED: core.txt cannot hold words")
        else:
            open(os.path.join(os.getcwd(), "item-%s.txt" % item), "w").write(
                "built by %s; saw core: %s\n" % (item, os.path.exists(os.path.join(os.getcwd(), "item-1.txt"))))
            # items 1 and 3 change the same line: their merge conflicts
            if item in ("1", "3"):
                open(os.path.join(os.getcwd(), "hello.py"), "a").write("# item %s\n" % item)
            text_message("Built item %s.\nVERDICT: PASS" % item)
    elif content.startswith("Unblock:"):
        # you answered a blocked worker: it finishes its item
        item = re.search(r"item (\S+)", content).group(1)
        open(os.path.join(os.getcwd(), "item-%s.txt" % item), "w").write("built after your answer\n")
        text_message("Thanks, built item %s.\nVERDICT: PASS" % item)
    elif content.startswith("You resolve a merge conflict"):
        path = os.path.join(os.getcwd(), "hello.py")
        src = re.sub(r"<<<<<<<[^\n]*\n|=======\n|>>>>>>>[^\n]*\n", "", open(path).read())
        open(path, "w").write(src)
        subprocess.run(["git", "add", "-A"], cwd=os.getcwd())
        subprocess.run(["git", "commit", "-q", "--no-edit"], cwd=os.getcwd())
        text_message("Kept both sides.\nVERDICT: PASS")
    elif content.startswith("You verify the XIDE mission"):
        text_message("Every criterion is met.\nVERDICT: PASS")
    elif content.startswith("chat:"):
        text_message("turn %d of this session" % turns[session])
    elif content.startswith("mcp:"):
        name, _, raw = content[4:].strip().partition(" ")
        inp = json.loads(raw) if raw.strip() else {}
        full, tid = "mcp__%s__%s" % (mcp, name), "toolu_m%d" % turns[session]
        out({"type": "assistant", "message": {"content": [
            {"type": "tool_use", "id": tid, "name": full, "input": inp}]}})
        ok = True
        if full not in (opt("--allowedTools") or "").split(",") and mode != "bypassPermissions":
            out({"type": "control_request", "request_id": "req-" + tid, "request": {
                "subtype": "can_use_tool", "tool_name": full, "input": inp, "tool_use_id": tid}})
            while True:
                r = read_msg()
                if r is None:
                    sys.exit(0)
                if r.get("type") == "control_response":
                    ok = r["response"]["response"]["behavior"] == "allow"
                    break
        if ok:
            res = mcp_call("tools/call", {"name": name, "arguments": inp})["result"]
            text = "".join(c.get("text", "") for c in res.get("content", []))
            out({"type": "user", "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": tid, "is_error": bool(res.get("isError")),
                 "content": text}]}})
            text_message("MCP said: " + text[:300])
        else:
            out({"type": "user", "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": tid, "is_error": True,
                 "content": "The user denied this action."}]}})
            text_message("OK, not done.")
    elif re.search(r"You are the (\w+) subagent", content):
        role = re.search(r"You are the (\w+) subagent", content).group(1)
        if role == "REVIEW":
            # a reviewer tries to edit; XIDE must refuse it (read-only role)
            allowed = ask("Edit", {"file_path": os.path.join(os.getcwd(), "hello.py"),
                                   "old_string": "x = 0", "new_string": "x = 1"}, "toolu_r1")
            text_message("Reviewed the diff.\nVERDICT: %s" % ("FAIL" if allowed else "PASS"))
        elif role == "TEST":
            # running the tests is on the role's allowlist: no approval needed
            ran = ask("Bash", {"command": "pytest -q", "description": "run tests"}, "toolu_b1")
            if not ran:
                text_message("Could not run tests.\nVERDICT: FAIL")
            elif turns[session] == 1:
                text_message("test_answer fails: expected 2.\nVERDICT: FAIL")
            else:
                text_message("All tests pass.\nVERDICT: PASS")
        elif role == "SECURITY":
            if turns[session] == 1:
                text_message("SQL injection in hello.py:3.\nVERDICT: FAIL")
            else:
                text_message("Fixed now.\nVERDICT: PASS")
        else:
            text_message("%s done.\nVERDICT: PASS" % role.title())
    elif content.startswith("tasks:"):
        # the task tools need no permission: tool_use, then its result
        steps = [("TaskCreate", {"subject": "Write tests", "description": "cover it"},
                  "Task #1 created successfully: Write tests"),
                 ("TaskCreate", {"subject": "Ship it", "description": "release"},
                  "Task #2 created successfully: Ship it"),
                 ("TaskUpdate", {"taskId": "1", "status": "completed"}, "Updated task #1 status"),
                 ("TaskUpdate", {"taskId": "2", "status": "in_progress"}, "Updated task #2 status")]
        for i, (name, inp, res) in enumerate(steps):
            tid = "toolu_t%d" % i
            out({"type": "assistant", "message": {"content": [
                {"type": "tool_use", "id": tid, "name": name, "input": inp}]}})
            out({"type": "user", "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": tid, "content": res}]}})
        text_message("Two tasks planned.")
    else:
        # like real Claude: a label block without a newline, then another block
        text_message("Feature: fix return value", "Let me fix it.\n")
        path = os.path.join(os.getcwd(), "hello.py")
        inp = {"file_path": path, "old_string": "return 1", "new_string": "return 2"}
        out({"type": "stream_event", "event": {"type": "message_start", "message": {"model": "mock"}}})
        out({"type": "stream_event", "event": {"type": "content_block_start", "index": 0,
                                                "content_block": {"type": "tool_use", "id": "toolu_1", "name": "Edit", "input": {}}}})
        out({"type": "assistant", "message": {"content": [{"type": "tool_use", "id": "toolu_1", "name": "Edit", "input": inp}]}})
        allowed = True
        if mode != "acceptEdits":
            out({"type": "control_request", "request_id": "req-1", "request": {
                "subtype": "can_use_tool", "tool_name": "Edit", "input": inp, "tool_use_id": "toolu_1"}})
            while True:
                r = read_msg()
                if r is None:
                    sys.exit(0)
                if r.get("type") == "control_response":
                    allowed = r["response"]["response"]["behavior"] == "allow"
                    break
        if allowed:
            src = open(path).read().replace("return 1", "return 2", 1)
            open(path, "w").write(src)
            out({"type": "user", "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": "toolu_1", "content": "The file hello.py has been updated."}]}})
            text_message("Done: answer() now returns 2.")
        else:
            out({"type": "user", "message": {"role": "user", "content": [
                {"type": "tool_result", "tool_use_id": "toolu_1", "is_error": True,
                 "content": "The user denied this action."}]}})
            text_message("OK, left unchanged.")
    out({"type": "result", "subtype": "success", "is_error": False, "session_id": session,
         "usage": {"input_tokens": 10, "cache_read_input_tokens": 100,
                   "cache_creation_input_tokens": 5, "output_tokens": 50},
         "modelUsage": {model: {"inputTokens": 10, "outputTokens": 50,
                                "contextWindow": 200000, "maxOutputTokens": 64000}}})
    over()
