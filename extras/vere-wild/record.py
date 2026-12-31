#!/usr/bin/env python3
"""Boot a new fake ~zod and record 4,160 HTTP requests for replay.py."""
import argparse
from http.client import HTTPConnection
from pathlib import Path
import subprocess
import tempfile
import time


def requests(pier):
    # "public" means regular Eyre routing. The loopback service goes to Lens.
    ports = (pier / ".http.ports").read_text().splitlines()
    port, = [int(line.split()[0]) for line in ports if line.endswith("insecure public")]
    client = HTTPConnection("127.0.0.1", port, timeout=10)
    paths = ["/~/name", "/~/host", "/~/ip", "/~/login"]
    try:
        for i in range(4160):
            path = paths[i % len(paths)]
            client.request("GET", path, headers={"X-Replay": str(i)})
            response = client.getresponse()
            response.read()
            if response.status != 200:
                raise RuntimeError(f"GET {path} returned {response.status}")
            if i % 32 == 31:
                client.close()
    finally:
        client.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("recorder", type=Path, help="Vere with fake-ship mDNS disabled")
    parser.add_argument("solid", type=Path)
    parser.add_argument("pier", type=Path, help="new directory for the recording")
    args = parser.parse_args()
    pier = args.pier.resolve()
    if pier.exists():
        parser.error("choose a new pier directory")
    command = [args.recorder.resolve(), "-F", "zod", "-B", args.solid.resolve(),
               "-l", "-t", "--no-dock", "--no-conn", "-b", "127.0.0.1", "-c", pier]
    with tempfile.TemporaryDirectory() as tmp:
        log = Path(tmp) / "boot.log"
        with log.open("wb") as output:
            proc = subprocess.Popen(command, stdin=subprocess.DEVNULL,
                                    stdout=output, stderr=subprocess.STDOUT)
            try:
                for _ in range(600):
                    if proc.poll() is not None:
                        raise RuntimeError(log.read_text())
                    if "): live" in log.read_text():
                        break
                    time.sleep(0.1)
                else:
                    raise TimeoutError(log.read_text())
                requests(pier)
            finally:
                proc.terminate()  # Vere handles SIGTERM by saving and shutting down.
                proc.wait(timeout=60)
            if proc.returncode:
                raise RuntimeError(log.read_text())
    print("Recorded 4,160 successful requests in", pier)


if __name__ == "__main__":
    main()
