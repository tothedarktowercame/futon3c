"""Advisory /tmp pressure check shared by the dispatch clients."""

import os

TMP_WARN_PCT = 90


def tmp_pressure_warning():
    """Return a warning line (without the caller's prefix), or None."""
    try:
        threshold = int(os.environ.get("FUTON_TMP_WARN_PCT", TMP_WARN_PCT))
    except ValueError:
        threshold = TMP_WARN_PCT
    if not 0 <= threshold <= 100:
        threshold = TMP_WARN_PCT

    try:
        fs = os.statvfs("/tmp")
    except OSError:
        return None  # advisory only; inability to measure must not stop dispatch
    used = 100 * (fs.f_blocks - fs.f_bavail)
    if fs.f_blocks <= 0 or used <= threshold * fs.f_blocks:
        return None

    pct = (used + fs.f_blocks - 1) // fs.f_blocks
    gib_per_block = fs.f_frsize / (1024 ** 3)
    return (f"WARNING /tmp is {pct}% full ({fs.f_bavail * gib_per_block:.1f} GB free "
            f"of {fs.f_blocks * gib_per_block:.0f} GB); a full /tmp makes Agency unusable. "
            'Tidy your scratch (see ~/code/CLAUDE.md "Tidy /tmp when the job ends").')
