#!/usr/bin/env python3
# Regression test for GitHub issue #3338:
#
# A --file option line inside a journal clears ledger's list of journal files
# while session_t::read_data() is still iterating over it, causing a segfault.
# read_data() must iterate over a snapshot of the file list so that mutating
# data_files during parsing cannot invalidate the loop.

import os
import shlex
import subprocess
import sys
import tempfile

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), os.pardir))
from LedgerHarness import sanitized_env  # noqa: E402

A_LEDGER = """\
--file other.ledger

2024/01/01 A
    Assets:A    1 FOO
    Equity
"""

B_LEDGER = """\
2024/01/02 B
    Assets:B    2 BAR
    Equity
"""

OTHER_LEDGER = """\
2024/01/03 O
    Assets:O    3 BAZ
    Equity
"""

# Command-line -f files are read from the snapshot; other.ledger is not pulled
# in by the in-journal --file during this read.
EXPECTED_TWO_FILES = """\
               2 BAR
               1 FOO  Assets
               1 FOO    A
               2 BAR    B
              -2 BAR
              -1 FOO  Equity
--------------------
                   0
"""


def main():
    if len(sys.argv) != 2:
        print("usage: 3338.py <path-to-ledger>", file=sys.stderr)
        return 2

    ledger = os.path.abspath(sys.argv[1])
    failed = 0

    env = sanitized_env()
    env.pop("HOME", None)

    def check(description, args, expected_stdout, cwd):
        nonlocal failed
        try:
            result = subprocess.run(
                [ledger] + args,
                cwd=cwd,
                env=env,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except subprocess.TimeoutExpired:
            result = None
        if result and result.returncode == 0 and result.stdout == expected_stdout:
            print(f"OK: {description}")
            return
        failed += 1
        print(f"FAIL: {description}")
        print(f"  command:  ledger {shlex.join(args)}")
        print(f"  cwd:      {cwd}")
        print(f"  expected: {expected_stdout!r}")
        if result is None:
            print("  actual:   (timed out after 60s)")
            return
        print(f"  actual:   {result.stdout!r} (exit {result.returncode})")
        if result.stderr:
            print(f"  stderr:   {result.stderr.strip()}")

    with tempfile.TemporaryDirectory() as root:
        a_path = os.path.join(root, "a.ledger")
        b_path = os.path.join(root, "b.ledger")
        other_path = os.path.join(root, "other.ledger")
        with open(a_path, "w") as f:
            f.write(A_LEDGER)
        with open(b_path, "w") as f:
            f.write(B_LEDGER)
        with open(other_path, "w") as f:
            f.write(OTHER_LEDGER)

        check(
            "--file in journal does not segfault with multiple -f",
            ["--args-only", "-f", a_path, "-f", b_path, "bal"],
            EXPECTED_TWO_FILES,
            cwd=root,
        )

        self_path = os.path.join(root, "self.ledger")
        with open(self_path, "w") as f:
            f.write("--file self.ledger\n")

        check(
            "self-referencing --file in journal exits cleanly",
            ["--args-only", "-f", self_path, "bal"],
            "",
            cwd=root,
        )

    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())