#!/usr/bin/env python3
"""Bridge a durable Agency background process into an Agency park dependency."""

import argparse
import json
import os
import time
from urllib.request import Request, urlopen


def alive(pid):
    try:
        os.kill(pid, 0)
        return True
    except ProcessLookupError:
        return False


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--pid", type=int, required=True)
    parser.add_argument("--dep-id", required=True)
    parser.add_argument("--poll-seconds", type=int, default=15)
    parser.add_argument("--deadline-seconds", type=int, default=10800)
    args = parser.parse_args()
    deadline = time.time() + args.deadline_seconds
    while alive(args.pid) and time.time() < deadline:
        time.sleep(args.poll_seconds)
    result = {"producer": "paperprinter-bg-park-bridge/v1", "pid": args.pid,
              "state": "exited" if not alive(args.pid) else "bridge-timeout"}
    request = Request("http://127.0.0.1:7070/api/alpha/park/complete",
                      data=json.dumps({"dep-id": args.dep_id, "result": result}).encode(),
                      headers={"Content-Type": "application/json"}, method="POST")
    with urlopen(request, timeout=15) as response:
        completion = json.load(response)
    print(json.dumps(completion, sort_keys=True))
    return 0 if completion.get("ok") else 1


if __name__ == "__main__":
    raise SystemExit(main())
