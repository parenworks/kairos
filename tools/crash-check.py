"""Exercise SBCL process death and model the loss of unsynced file contents."""
# SPDX-License-Identifier: AGPL-3.0-or-later

import subprocess
import tempfile
from pathlib import Path


WORKER = Path(__file__).resolve().with_name("crash-worker.lisp")


def command(mode, path, a, b):
    return ["sbcl", "--noinform", "--non-interactive", "--load", str(WORKER),
            "--end-toplevel-options", mode, str(path), str(a), str(b)]


def run(mode, path, a, b, expected=0):
    result = subprocess.run(command(mode, path, a, b), timeout=30,
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != expected:
        raise RuntimeError(f"{mode} {a} {b}: exit {result.returncode}\n{result.stdout}")
    return result.stdout


def check_lock(root):
    path = root / "exclusive.log"
    with subprocess.Popen(command("hold", path, 0, 0), stdin=subprocess.PIPE,
                          stdout=subprocess.PIPE, text=True) as owner:
        try:
            for line in owner.stdout:
                if line.strip() == "LOCKED":
                    break
            else:
                raise RuntimeError("Writer did not acquire its lock")
            failure = run("hold", path, 0, 0, expected=1)
            if "Writer lock unavailable" not in failure:
                raise RuntimeError(failure)
        finally:
            owner.communicate("\n", timeout=10)
    print("PASS competing SBCL writer")


def main():
    stages = [(name, 1) for name in ("before-append", "frame-header", "after-append",
                                     "before-sync", "after-sync", "before-publish", "ack")]
    stages += [(name, n) for n in (1, 2)
               for name in ("before-rename", "after-rename", "directory-synced")]
    with tempfile.TemporaryDirectory(prefix="kairos-crash-") as tmp:
        root = Path(tmp)
        check_lock(root)
        for point, occurrence in stages:
            path = root / f"{point}-{occurrence}.log"
            report = run("cut", path, point, occurrence, expected=83)
            acknowledged = [int(s[4:]) for s in report.splitlines() if s.startswith("ACK ")]
            if acknowledged not in ([1], [1, 2]):
                raise RuntimeError(report)
            minimum = 2 if point in ("after-sync", "before-publish") else max(acknowledged)
            maximum = 1 if point in ("before-append", "frame-header") else 2
            if point == "before-sync":
                data = path.read_bytes()
                start = 12 + int.from_bytes(data[4:8], "big")
                for length in (start, start + 2, start + 9, len(data) - 1):
                    copy = root / f"lost-{length}.log"
                    copy.write_bytes(data[:length])
                    run("check", copy, 1, 1)
                print("PASS four simulated lost-write prefixes")
            run("check", path, minimum, maximum)
            print(f"PASS {point} {occurrence}, acknowledged {acknowledged}")


if __name__ == "__main__":
    main()
