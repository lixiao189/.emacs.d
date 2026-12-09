#!/usr/bin/env python3
"""Deterministic stdio LSP server for completion integration tests."""

import argparse
import json
import os
import re
import sys
import threading
import time


def options():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--delay", type=float, default=0)
    parser.add_argument("--resolve-delay", type=float, default=0)
    parser.add_argument("--resolve", choices=("off", "ok", "error", "timeout"), default="off")
    parser.add_argument("--triggers", default='[".", "::", "->"]', type=json.loads)
    parser.add_argument("--encoding", choices=("utf-8", "utf-16", "utf-32"), default="utf-16")
    parser.add_argument("--scenario", default="complete")
    parser.add_argument("--plan", default=[], type=json.loads,
                        help="JSON array of per-completion overrides (scenario, delay, count, result)")
    parser.add_argument("--count", type=int, default=0)
    parser.add_argument("--honor-cancel", action="store_true")
    parser.add_argument("--sync-kind", type=int,
                        default=int(os.environ.get("MOCK_SYNC_KIND", "1")),
                        help="textDocumentSync kind: 1 full, 2 incremental")
    parser.add_argument("--no-completion", action="store_true",
                        help="omit the completionProvider capability")
    parser.add_argument("--log", help="JSONL request log")
    return parser.parse_args()


def read_message(stream):
    headers = {}
    while line := stream.readline():
        if line in (b"\r\n", b"\n"):
            return json.loads(stream.read(int(headers[b"content-length"])))
        key, _, value = line.partition(b":")
        headers[key.lower()] = value.strip()
    return None


def units(text, encoding):
    if encoding == "utf-8":
        return len(text.encode("utf-8"))
    if encoding == "utf-16":
        return len(text.encode("utf-16-le")) // 2
    return len(text)


def index(line, character, encoding):
    for offset in range(len(line) + 1):
        if units(line[:offset], encoding) == character:
            return offset
    raise ValueError(f"Invalid {encoding} position {character}")


def position(line, character):
    return {"line": line, "character": character}


def edit(line, start, end, text):
    return {"range": {"start": position(line, start), "end": position(line, end)},
            "newText": text}


def offset_of(text, pos, encoding):
    """Absolute character offset for an LSP position in TEXT."""
    lines = text.split("\n")
    line_no, character = pos["line"], pos["character"]
    before = sum(len(line) + 1 for line in lines[:line_no])
    return before + index(lines[line_no], character, encoding)


def apply_change(text, change, encoding):
    """Apply an LSP content change, replacing the entire text if it has no range."""
    if "range" not in change:
        return change["text"]
    start = offset_of(text, change["range"]["start"], encoding)
    end = offset_of(text, change["range"]["end"], encoding)
    return text[:start] + change["text"] + text[end:]


class Server:
    def __init__(self, args):
        self.args = args
        self.documents = {}
        self.pending = {}
        self.deferred_edits = {}
        self.lock = threading.Lock()
        self.log_lock = threading.Lock()
        self.sequence = 0

    @staticmethod
    def write(message):
        body = json.dumps({"jsonrpc": "2.0", **message}, ensure_ascii=False).encode()
        sys.stdout.buffer.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
        sys.stdout.buffer.flush()

    def reply(self, request_id, result=None, error=None, delay=0):
        def deliver():
            with self.lock:
                if self.pending.pop(request_id, None) is not None:
                    self.write({"id": request_id, **({"error": error} if error else {"result": result})})
                    # Record the reply after flushing it to stdout.
                    # Tests can separately check that Emacs dispatched it.
                    self.log({"reply": request_id}, method=None)

        timer = threading.Timer(delay, deliver)
        timer.daemon = True
        with self.lock:
            self.pending[request_id] = timer
        timer.start()

    def log(self, message, **fields):
        if self.args.log:
            line = json.dumps({**message, **fields, "time": time.monotonic()}) + "\n"
            with self.log_lock:
                with open(self.args.log, "a", encoding="utf-8") as stream:
                    stream.write(line)

    def items(self, scenario, count, sequence, params, text):
        labels = [f"Widget{i:05d}" for i in range(count)] if count else ["Widget", "Window", "write"]
        if scenario == "revision":
            labels = ["Widget", "Wing"] if sequence == 1 else ["Widget", "Wizard", "Wizened"]
        elif scenario in ("snippet", "textedit", "insertreplace", "overloads", "bad-edit", "resolve-edit"):
            labels = ["Widget", "Widget"] if scenario == "overloads" else ["Widget"]
        items = []
        for ordinal, label in enumerate(labels):
            item = {"label": label, "kind": 3, "sortText": f"{ordinal:05d}",
                    "detail": f"revision {sequence}, item {ordinal}"}
            if self.args.resolve != "off":
                item["data"] = {"sequence": sequence, "ordinal": ordinal}
            if scenario == "snippet":
                item.update(insertTextFormat=2, insertText="Widget(${1:arg})$0")
            if scenario in ("textedit", "insertreplace", "overloads", "bad-edit", "resolve-edit", "revision"):
                pos = params["position"]
                line_number, character = pos["line"], pos["character"]
                lines = text.split("\n")
                line = lines[line_number]
                cursor = index(line, character, self.args.encoding)
                preceding = re.search(r"\w*$", line[:cursor])
                following = re.match(r"\w*", line[cursor:])
                begin = units(line[:preceding.start()], self.args.encoding)
                end = character + units(following.group(), self.args.encoding)
                replacement = f"{label}_{sequence}_{ordinal}"
                change = edit(line_number, begin, end, replacement)
                if scenario == "insertreplace":
                    change["replace"] = change.pop("range")
                    change["insert"] = edit(line_number, begin, character, "")["range"]
                item["textEdit"] = change
                if scenario in ("textedit", "insertreplace", "bad-edit", "resolve-edit"):
                    tail = units(lines[-1], self.args.encoding)
                    item["additionalTextEdits"] = [edit(0, 0, 0, "import;\n"),
                                                   edit(len(lines) - 1, tail, tail, "\n// tail")]
                    if scenario == "resolve-edit":
                        self.deferred_edits[sequence, ordinal] = item.pop("additionalTextEdits")
                    if scenario == "bad-edit":
                        item["additionalTextEdits"].append(edit(line_number, begin, end, "overlap"))
            items.append(item)
        return items

    def completion(self, message):
        self.sequence += 1
        params = message["params"]
        document = self.documents[params["textDocument"]["uri"]]
        text, version = document["text"], document["version"]
        self.log(message, text=text, version=version, sequence=self.sequence)
        plan = self.args.plan[self.sequence - 1] if self.sequence <= len(self.args.plan) else {}
        scenario = plan.get("scenario", self.args.scenario)
        delay = plan.get("delay", self.args.delay)
        request_id = message["id"]
        if scenario == "timeout":
            return
        if scenario == "error":
            self.reply(request_id, error={"code": -32603, "message": "mock completion error"}, delay=delay)
            return
        if "result" in plan:
            result = plan["result"]
        elif scenario == "null":
            result = None
        elif scenario == "empty-array":
            result = []
        elif scenario in ("empty", "empty-incomplete"):
            result = {"isIncomplete": scenario == "empty-incomplete", "items": []}
        elif scenario == "malformed":
            result = {"unexpected": True}
        else:
            items = self.items(scenario, plan.get("count", self.args.count), self.sequence, params, text)
            result = items if scenario == "array" else {
                "isIncomplete": scenario == "incomplete" or (scenario == "revision" and self.sequence == 1),
                "items": items,
            }
        self.reply(request_id, result=result, delay=delay)

    def dispatch(self, message):
        method = message.get("method")
        request_id = message.get("id")
        params = message.get("params", {})
        if method == "textDocument/completion":
            self.completion(message)
            return True
        # didChange logs its own entry with sync metadata below; avoid a
        # duplicate generic record for it.
        if method != "textDocument/didChange":
            self.log(message)
        if method == "initialize":
            capabilities = {
                "positionEncoding": self.args.encoding,
                "textDocumentSync": self.args.sync_kind,
            }
            if not self.args.no_completion:
                capabilities["completionProvider"] = {
                    "triggerCharacters": self.args.triggers,
                    "resolveProvider": self.args.resolve != "off",
                }
            self.reply(request_id, {"capabilities": capabilities})
        elif method == "textDocument/didOpen":
            document = params["textDocument"]
            self.documents[document["uri"]] = document
        elif method == "textDocument/didChange":
            document = params["textDocument"]
            uri = document["uri"]
            current = self.documents.get(uri, {"text": "", "version": 0})
            text = current.get("text", "")
            changes = params.get("contentChanges", [])
            if self.args.sync_kind == 2:
                for change in changes:
                    text = apply_change(text, change, self.args.encoding)
            elif changes:
                text = changes[-1]["text"]
            self.documents[uri] = {**current, **document, "text": text}
            self.log(message, syncKind=self.args.sync_kind,
                     encoding=self.args.encoding, version=document.get("version"),
                     changes=changes, text=text)
        elif method == "completionItem/resolve":
            if self.args.resolve == "ok":
                resolved = {**params, "documentation": {
                    "kind": "plaintext", "value": f"Resolved documentation for {params['label']}."}}
                data = params.get("data", {})
                edits = self.deferred_edits.get((data.get("sequence"), data.get("ordinal")))
                if edits:
                    resolved["additionalTextEdits"] = edits
                self.reply(request_id, resolved, delay=self.args.resolve_delay)
            elif self.args.resolve == "error":
                self.reply(request_id, error={"code": -32603, "message": "mock resolve error"},
                           delay=self.args.resolve_delay)
        elif method == "$/cancelRequest" and self.args.honor_cancel:
            with self.lock:
                if timer := self.pending.pop(params["id"], None):
                    timer.cancel()
        elif method == "exit":
            return False
        elif request_id is not None:
            self.reply(request_id)
        return True

    def run(self):
        while (message := read_message(sys.stdin.buffer)) is not None:
            if not self.dispatch(message):
                break


if __name__ == "__main__":
    Server(options()).run()
