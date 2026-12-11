#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Writes snapshots like nvtop -l, for the tests of nvtop-aggregate."""

import argparse
import json
import sys
import time


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--host")
    parser.add_argument("--name", default="GPU")
    parser.add_argument("--pci", default="0000:01:00.0")
    parser.add_argument("--pid", default="7")
    parser.add_argument("--util", default="40%")
    parser.add_argument("--count", type=int, default=1000)
    parser.add_argument("--interval", type=float, default=0.1)
    # Stops writing for --pause seconds after --pause-after updates
    parser.add_argument("--pause-after", type=int, default=-1)
    parser.add_argument("--pause", type=float, default=0.0)
    # Lets the tests find the sources left running
    parser.add_argument("--tag")
    args = parser.parse_args()
    for i in range(args.count):
        if i == args.pause_after:
            time.sleep(args.pause)
        device = {
            "device_name": args.name,
            "pci": args.pci,
            "gpu_util": args.util,
            "processes": [{"pid": args.pid, "cmdline": "train", "gpu_usage": args.util}],
        }
        snapshot = {"nvtop_snapshot_format_version": 1, "host": args.host, "devices": [device]}
        try:
            sys.stdout.write(json.dumps(snapshot, indent=1) + "\n")
            sys.stdout.flush()
        except BrokenPipeError:
            return
        time.sleep(args.interval)


if __name__ == "__main__":
    main()
