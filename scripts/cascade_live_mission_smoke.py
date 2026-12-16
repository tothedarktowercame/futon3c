#!/usr/bin/env python3
"""Independent smoke check for the M-formal-cascade-live public walkthrough."""

from __future__ import annotations

import argparse
import html
import re
import urllib.request
from pathlib import Path


REQUIRED_CARDS = {
    "cascade-registry": "authority registry",
    "registry-hall-war-machine": "War Machine hall",
    "registry-hall-futon": "FUTON hall",
    "registry-hall-triangle-cubed": "Triangle Cubed hall",
    "registry-room-wm-hazel-alignment": "WM alignment room",
    "registry-room-wm-hazel-realignment": "WM repair room",
    "registry-room-test-warrant-registry": "test-warrant room",
    "registry-room-inbox-zero": "inbox-zero room",
    "registry-room-cascade-live-liveness": "liveness room",
    "registry-room-tc-exchange-benefits": "TC benefit room",
    "cascade-specification-transformations": "typed transformation browser",
    "cascade-demo-proposal": "proposal refusal",
    "cascade-demo-admission": "benefit admission",
    "cascade-demo-counterfactual": "counterfactual",
}

REQUIRED_TEXT = (
    "wm-residual/missing-concrete-three-layer-denominator",
    "proposal-cannot-declare-completion",
    "missing-beneficiary",
    "missing-causal-mechanism",
    "Preserved claims",
    "Changed claims",
    "Invalidated claims",
    "PaperPrinter",
    "Dallas",
)


def load(target: str) -> str:
    if target.startswith(("http://", "https://")):
        with urllib.request.urlopen(target, timeout=20) as response:
            if response.status != 200:
                raise AssertionError(f"HTTP {response.status}")
            return response.read().decode("utf-8")
    return Path(target).read_text(encoding="utf-8")


def check(page: str) -> None:
    card_ids = set(re.findall(r'<article class="[^"]*\bcard\b[^"]*" id="([^"]+)"', page))
    missing_cards = [label for card, label in REQUIRED_CARDS.items() if card not in card_ids]
    text = html.unescape(re.sub(r"<[^>]+>", " ", page))
    missing_text = [value for value in REQUIRED_TEXT if value not in text]
    if missing_cards or missing_text:
        raise AssertionError("; ".join(filter(None, (
            "missing cards: " + ", ".join(missing_cards) if missing_cards else "",
            "missing text: " + ", ".join(missing_text) if missing_text else ""))))


def self_test() -> None:
    complete = "".join(f'<article class="card" id="{card}"></article>' for card in REQUIRED_CARDS)
    complete += " ".join(REQUIRED_TEXT)
    check(complete)
    for card in REQUIRED_CARDS:
        planted = complete.replace(f'id="{card}"', 'id="planted-missing-card"', 1)
        try:
            check(planted)
        except AssertionError:
            pass
        else:
            raise AssertionError(f"missing-card plant escaped: {card}")
    for value in REQUIRED_TEXT:
        try:
            check(complete.replace(value, "planted-missing-text", 1))
        except AssertionError:
            pass
        else:
            raise AssertionError(f"missing-text plant escaped: {value}")
    print(f"CASCADE LIVE MISSION SMOKE SELFTEST OK plants={len(REQUIRED_CARDS) + len(REQUIRED_TEXT)}")


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("target", nargs="?")
    parser.add_argument("--self-test", action="store_true")
    args = parser.parse_args()
    if args.self_test:
        self_test()
    elif args.target:
        check(load(args.target))
        print(f"CASCADE LIVE MISSION SMOKE OK target={args.target} cards={len(REQUIRED_CARDS)}")
    else:
        parser.error("give a page path/URL or --self-test")


if __name__ == "__main__":
    main()
