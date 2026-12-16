"""Opt-in periodic stack traces for slow PaperPrinter corpus workers."""

import faulthandler
import os

trace_path = os.environ.get("PAPERPRINTER_TRACE_FILE")
if trace_path:
    trace_stream = open(trace_path, "a", buffering=1)
    faulthandler.enable(file=trace_stream, all_threads=True)
    faulthandler.dump_traceback_later(60, repeat=True, file=trace_stream, exit=False)
