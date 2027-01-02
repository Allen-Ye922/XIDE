"""Tiny SSE mock of the Anthropic and OpenAI chat APIs for XIDE tests.

Scenario (decided by how many tool results the conversation already has):
  0 results -> text + read_file(hello.py)
  1 result  -> edit_file(hello.py, "return 1" -> "return 2")
  2 results -> final text, end of turn
A conversation that holds a "CUT-<id>" word has its first reply cut off
midway, the connection dropped, as a network failure does.
Every request body and its headers are appended to $XIDE_MOCK_LOG.
The models in BAD fail, each the way some provider does.
"""
import json
import os
import re
import sys
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

LOG = os.environ.get("XIDE_MOCK_LOG", "/dev/null")
THINK = float(os.environ.get("XIDE_MOCK_THINK", "0"))  # seconds before each reply


def count_results_anthropic(body):
    n = 0
    for m in body.get("messages", []):
        if isinstance(m.get("content"), list):
            n += sum(1 for b in m["content"] if b.get("type") == "tool_result")
    return n


def count_results_openai(body):
    return sum(1 for m in body.get("messages", []) if m.get("role") == "tool")


STEPS = [
    ("read_file", {"path": "hello.py"}, "Let me look at the file first."),
    ("edit_file", {"path": "hello.py", "old_string": "return 1",
                   "new_string": "return 2", "purpose": "fix return value"}, ""),
    (None, None, "Done: answer() now returns 2."),
]


CUT_DONE = set()

# model -> (status, body): what is wrong as a string, in an array, with status 200
BAD = {"mock-bad-string": (404, {"error": "model not found"}),
       "mock-bad-array": (400, [{"error": {"code": 400, "message": "API key not valid"}}]),
       "mock-bad-200": (200, {"error": {"message": "quota used up"}})}


class H(BaseHTTPRequestHandler):
    def log_message(self, *a):
        pass

    def sse(self, events, openai=False):
        self.send_response(200)
        self.send_header("content-type", "text/event-stream")
        self.end_headers()
        slow = getattr(self, "slow", False)
        for ev in events:
            if slow:
                time.sleep(0.6)
            if not openai:
                self.wfile.write(f"event: {ev['type']}\n".encode())
            self.wfile.write(b"data: " + json.dumps(ev, ensure_ascii=False).encode() + b"\n\n")
            self.wfile.flush()
        if openai:
            self.wfile.write(b"data: [DONE]\n\n")

    def do_GET(self):
        self.send_response(200)
        self.send_header("content-type", "application/json")
        self.end_headers()
        self.wfile.write(json.dumps({"data": [{"id": "mock-model-a"}, {"id": "mock-model-b"}]}).encode())

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["content-length"])))
        with open(LOG, "a") as f:
            f.write(json.dumps({"path": self.path, "headers": dict(self.headers), "body": body},
                               ensure_ascii=False) + "\n")
        if self.path.endswith("/auth/keys"):
            ok = body.get("code") == "good-code" and len(body.get("code_verifier", "")) >= 43
            self.send_response(200 if ok else 403)
            self.send_header("content-type", "application/json")
            self.end_headers()
            self.wfile.write(json.dumps({"key": "sk-or-v1-" + "ab" * 32} if ok else {"error": "bad code"}).encode())
            return
        time.sleep(THINK)
        self.slow = "slow" in body.get("model", "")
        if body.get("model") == "mock-error":
            self.send_response(401)
            self.send_header("content-type", "application/json")
            self.end_headers()
            self.wfile.write(b'{"type":"error","error":{"type":"authentication_error","message":"invalid x-api-key"}}')
            return
        if body.get("model") in BAD:
            status, what = BAD[body["model"]]
            self.send_response(status)
            self.send_header("content-type", "application/json")
            self.end_headers()
            self.wfile.write(json.dumps(what).encode())
            return
        if body.get("model") == "mock-bad-late":
            # a reply that starts, then the provider gives up
            if self.path.endswith("/v1/messages"):
                self.sse([{"type": "message_start", "message": {"model": body["model"], "usage": {"input_tokens": 5}}},
                          {"type": "content_block_start", "index": 0, "content_block": {"type": "text", "text": ""}},
                          {"type": "content_block_delta", "index": 0, "delta": {"type": "text_delta", "text": "Half"}},
                          {"type": "error", "error": {"type": "overloaded_error", "message": "Overloaded"}}])
            else:
                self.sse([{"choices": [{"index": 0, "delta": {"content": "Half"}}]},
                          {"error": {"message": "Overloaded"}}], openai=True)
            return
        cut = re.search(r"CUT-\w+", json.dumps(body.get("messages", [])))
        if cut and cut.group(0) not in CUT_DONE and self.path.endswith("/v1/messages"):
            # a reply that starts, then the connection drops
            CUT_DONE.add(cut.group(0))
            self.send_response(200)
            self.send_header("content-type", "text/event-stream")
            self.send_header("content-length", "100000")
            self.end_headers()
            for ev in ({"type": "message_start", "message": {"model": body["model"], "usage": {"input_tokens": 5}}},
                       {"type": "content_block_start", "index": 0, "content_block": {"type": "text", "text": ""}},
                       {"type": "content_block_delta", "index": 0, "delta": {"type": "text_delta", "text": "Half an ans"}}):
                self.wfile.write(f"event: {ev['type']}\ndata: {json.dumps(ev)}\n\n".encode())
            self.wfile.flush()
            self.close_connection = True
            return
        if self.path.endswith("/v1/messages"):
            tool, inp, text = STEPS[min(count_results_anthropic(body), 2)]
            evs = [{"type": "message_start", "message": {"model": body["model"], "usage": {
                "input_tokens": 100, "cache_read_input_tokens": 10, "cache_creation_input_tokens": 0}}}]
            i = 0
            evs.append({"type": "content_block_start", "index": i,
                        "content_block": {"type": "thinking", "thinking": "", "signature": ""}})
            evs.append({"type": "content_block_delta", "index": i,
                        "delta": {"type": "signature_delta", "signature": "sig123"}})
            evs.append({"type": "content_block_stop", "index": i})
            i += 1
            if text:
                evs.append({"type": "content_block_start", "index": i,
                            "content_block": {"type": "text", "text": ""}})
                for part in (text[:3], text[3:]):
                    evs.append({"type": "content_block_delta", "index": i,
                                "delta": {"type": "text_delta", "text": part}})
                evs.append({"type": "content_block_stop", "index": i})
                i += 1
            if tool:
                js = json.dumps(inp, ensure_ascii=False)
                evs.append({"type": "content_block_start", "index": i, "content_block": {
                    "type": "tool_use", "id": f"toolu_{i}_{count_results_anthropic(body)}",
                    "name": tool, "input": {}}})
                mid = len(js) // 2
                for part in (js[:mid], js[mid:]):
                    evs.append({"type": "content_block_delta", "index": i,
                                "delta": {"type": "input_json_delta", "partial_json": part}})
                evs.append({"type": "content_block_stop", "index": i})
            evs.append({"type": "message_delta", "delta": {
                "stop_reason": "tool_use" if tool else "end_turn"}, "usage": {"output_tokens": 50}})
            evs.append({"type": "message_stop"})
            self.sse(evs)
        else:
            tool, inp, text = STEPS[min(count_results_openai(body), 2)]
            evs = []
            if text:
                evs.append({"choices": [{"index": 0, "delta": {"content": text}}]})
            if tool:
                js = json.dumps(inp, ensure_ascii=False)
                evs.append({"choices": [{"index": 0, "delta": {"tool_calls": [{
                    "index": 0, "id": f"call_{count_results_openai(body)}", "type": "function",
                    "function": {"name": tool, "arguments": js[:5]}}]}}]})
                evs.append({"choices": [{"index": 0, "delta": {"tool_calls": [{
                    "index": 0, "function": {"arguments": js[5:]}}]}}]})
            evs.append({"choices": [{"index": 0, "delta": {},
                                     "finish_reason": "tool_calls" if tool else "stop"}]})
            evs.append({"choices": [], "usage": {"prompt_tokens": 80, "completion_tokens": 20}})
            self.sse(evs, openai=True)


if __name__ == "__main__":
    srv = ThreadingHTTPServer(("127.0.0.1", 0), H)
    print(srv.server_address[1], flush=True)
    srv.serve_forever()
