Title: E-find-B3-GAP

Requisition: E-find-B3-GAP — locate producer code for B3 and GAP messages

Summary:
Search the codebase for the producers of the B3 and GAP diagnostic messages encountered by the PaperPrinter board (messages labelled B3.* and GAP). Return file paths, function names, and line snippets where those messages are emitted, and indicate whether they are in mfuton-share, futon3c, or another repo.

Details:
- Search patterns: the exact message strings seen in the catalogue and board flags (e.g. B3, GAP, D2.5g) and variants; grep for 'B3' 'GAP' 'D2.5' and the specific message text snippets from red-note-catalogue.md.
- Prioritise producers under these repos: ~/code/mfuton-share, ~/code/futon3c, ~/code/futon4.
- If the producer is a detector in futon4/futon3c, return the function that emits the check and a suggested small change to generalise it (one-line suggestion). If the producer is not in the reachable repos, report where it appears to come from.

Input:
- red-note-catalogue.md at ~/storage/paperprinter-aligned/red-note-catalogue.md

Output:
- JSON at /tmp/find-B3-GAP-<agent-id>.json with keys {"ok":bool,"matches":[{"file":...,"line":...,"snippet":...}],"errors":[]}
- stdout one-line summary counts and path to JSON

Auth: run as Kimi agent (kimi-3). If blocked, report exact missing artifact.
