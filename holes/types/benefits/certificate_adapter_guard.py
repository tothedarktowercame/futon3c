#!/usr/bin/env python3
"""Small harness gate for certificate-only Python adapters."""

import ast
import json
from pathlib import Path
import sys

manifest_path = Path(sys.argv[1])
manifest = json.loads(manifest_path.read_text())
if manifest.get("input") != "stdin-json-certificate-only" or manifest.get("domain_reads") != []:
    raise SystemExit("manifest does not declare a certificate-only adapter")
adapter_path = manifest_path.with_name(manifest["adapter"])
tree = ast.parse(adapter_path.read_text(), filename=str(adapter_path))
forbidden_imports = {"cascade_store", "pathlib", "subprocess", "urllib", "requests", "os"}
for node in ast.walk(tree):
    if isinstance(node, ast.Import):
        names = {alias.name.split(".", 1)[0] for alias in node.names}
        if names & forbidden_imports:
            raise SystemExit("adapter imports a domain or filesystem module")
    if isinstance(node, ast.ImportFrom) and (node.module or "").split(".", 1)[0] in forbidden_imports:
        raise SystemExit("adapter imports a domain or filesystem module")
    if isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and node.func.id == "open":
        raise SystemExit("adapter opens a file")
print(json.dumps({"status": "accepted", "adapter": str(adapter_path),
                  "boundary": "stdin-json-certificate-only"}))
