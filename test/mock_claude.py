#!/usr/bin/env python3
"""A stand-in for the Claude Code CLI, speaking its stream-json protocol.

Scenario per user message: stream "Feature: fix return value", call Edit on
hello.py (return 1 -> return 2), ask for permission unless the mode accepts
edits, then answer.  "chat:" messages just get a text reply that says which
turn of the session it is (so --resume can be checked).  Every invocation's
arguments are appended to $XIDE_MOCK_CLAUDE_LOG.
"""
import json, os, sys, uuid

args = sys.argv[1:]
log = os.environ.get("XIDE_MOCK_CLAUDE_LOG", "/dev/null")
with open(log, "a") as f:
    f.write(json.dumps(args) + "\n")

if args[:2] == ["auth", "status"]:
    print(json.dumps({"loggedIn": True, "authMethod": "claude.ai", "subscriptionType": "pro"}))
    sys.exit(0)

def opt(name):
    return args[args.index(name) + 1] if name in args else None

session = opt("--resume") or str(uuid.uuid4())
mode = opt("--permission-mode") or "default"
state_file = log + ".turns"
turns = json.load(open(state_file)) if os.path.exists(state_file) else {}

def out(o):
    sys.stdout.write(json.dumps(o) + "\n"); sys.stdout.flush()

def text_message(*texts):
    """One assistant message with a text block per TEXTS item."""
    out({"type": "stream_event", "event": {"type": "message_start", "message": {"model": "mock"}}})
    for i, text in enumerate(texts):
        out({"type": "stream_event", "event": {"type": "content_block_start", "index": i,
                                                "content_block": {"type": "text", "text": ""}}})
        for piece in [text[:10], text[10:]]:
            out({"type": "stream_event", "event": {"type": "content_block_delta", "index": i,
                                                    "delta": {"type": "text_delta", "text": piece}}})
    out({"type": "assistant", "message": {"content": [{"type": "text", "text": t} for t in texts]},
         "session_id": session})

def read_msg():
    line = sys.stdin.readline()
    return json.loads(line) if line.strip() else None

while True:
    msg = read_msg()
    if msg is None:
        break
    if msg.get("type") != "user":
        continue
    content = msg["message"]["content"]
    turns[session] = turns.get(session, 0) + 1
    json.dump(turns, open(state_file, "w"))
    model = {"opus": "claude-opus-5-5", "haiku": "claude-haiku-5-5"}.get(opt("--model"), "claude-sonnet-5-5")
    out({"type": "system", "subtype": "init", "session_id": session, "cwd": os.getcwd(), "model": model})
    out({"type": "rate_limit_event", "rate_limit_info": {"status": "allowed", "unifiedWindows": {
        "five_hour": {"utilization": 0.42, "resetsAt": 4102444800, "status": "allowed"},
        "seven_day": {"utilization": 0.1, "resetsAt": 4102444800, "status": "allowed"}}}})
    if content.startswith("chat:"):
        text_message("turn %d of this session" % turns[session])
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
                   "cache_creation_input_tokens": 5, "output_tokens": 50}})
