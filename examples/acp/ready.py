#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Edward Kmett
# SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
"""A standalone ACP v1 provider for checking editor setup over stdio."""

import json
import sys


def send(**message):
    print(json.dumps({"jsonrpc": "2.0", **message}), flush=True)


def error(request_id, code, message):
    send(id=request_id, error={"code": code, "message": message})


def main():
    initialized = False
    session = None
    next_session = 1

    for line in sys.stdin.buffer:
        try:
            request = json.loads(line)
        except ValueError:
            error(None, -32700, "Parse error")
            continue

        if (not isinstance(request, dict) or request.get("jsonrpc") != "2.0"
                or not isinstance(request.get("method"), str)):
            error(None, -32600, "Invalid request")
            continue
        if "id" not in request:
            continue
        request_id = request["id"]
        if request_id is not None and type(request_id) not in (str, int):
            error(None, -32600, "Invalid request")
            continue

        method = request["method"]
        params = request.get("params", {})
        if not isinstance(params, dict):
            error(request_id, -32602, "Invalid params")
        elif method == "initialize":
            initialized = True
            send(id=request_id, result={"protocolVersion": 1, "agentCapabilities": {}})
        elif method == "session/new" and initialized:
            session = f"ready-{next_session}"
            next_session += 1
            send(id=request_id, result={"sessionId": session})
        elif method == "session/prompt" and session is not None:
            if params.get("sessionId") != session or not isinstance(params.get("prompt"), list):
                error(request_id, -32602, "Invalid params")
                continue
            send(method="session/update", params={
                "sessionId": session,
                "update": {
                    "sessionUpdate": "agent_message_chunk",
                    "content": {"type": "text", "text": "Ready."},
                },
            })
            send(id=request_id, result={"stopReason": "end_turn"})
        elif method in ("session/new", "session/prompt"):
            error(request_id, -32602, "Initialize and open a session first")
        else:
            error(request_id, -32601, "Method not found")


if __name__ == "__main__":
    main()
