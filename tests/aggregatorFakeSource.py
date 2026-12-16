#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Writes snapshots like nvtop -l, a JSON text sequence (RFC 7464), for the
tests of nvtop-aggregate."""

import argparse
import json
import sys
import time


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--host")
    parser.add_argument("--name", default="GPU")
    parser.add_argument("--pci", default="0000:01:00.0")
    # More devices: GPU1, GPU2... after the first, at the next PCI buses
    parser.add_argument("--devices", type=int, default=1)
    parser.add_argument("--pid", type=int, default=7)
    parser.add_argument("--util", type=int, default=40)
    parser.add_argument("--count", type=int, default=1000)
    parser.add_argument("--interval", type=float, default=0.1)
    # Stops writing for --pause seconds after --pause-after updates
    parser.add_argument("--pause-after", type=int, default=-1)
    parser.add_argument("--pause", type=float, default=0.0)
    # Lets the tests find the sources left running
    parser.add_argument("--tag")
    # Only the RS before each snapshot, as other RFC 7464 writers put it
    parser.add_argument("--no-closing-rs", action="store_true")
    # The "time" of the updates: nvtop's clock, or, for a recording written
    # at once, --time-step milliseconds apart
    parser.add_argument("--time-step", type=int)
    # A clock running that many times faster than the real one
    parser.add_argument("--time-rate", type=float, default=1.0)
    # Adds that many milliseconds to the time after --jump-after updates
    parser.add_argument("--jump-after", type=int, default=-1)
    parser.add_argument("--jump", type=int, default=0)
    # The update_interval written, by default --interval, as nvtop -l
    parser.add_argument("--update-interval", type=int)
    args = parser.parse_args()
    start = int(time.monotonic() * 1000)
    for i in range(args.count):
        if i == args.pause_after:
            time.sleep(args.pause)
        device = {
            "device_name": args.name,
            "pci": args.pci,
            "gpu_util": args.util,
            "processes": [{"pid": args.pid, "cmdline": "train", "gpu_usage": args.util}],
        }
        devices = [device] + [
            dict(device, device_name="%s%d" % (args.name, n), pci="0000:%02x:00.0" % (n + 1)) for n in range(1, args.devices)
        ]
        if args.time_step is not None:
            written = start + i * args.time_step
        else:
            written = start + int((time.monotonic() * 1000 - start) * args.time_rate)
        if args.jump_after >= 0 and i >= args.jump_after:
            written += args.jump
        snapshot = {"nvtop_snapshot_format_version": 1, "time": written, "host": args.host, "devices": devices}
        interval = args.update_interval if args.update_interval is not None else int(args.interval * 1000)
        if interval:
            snapshot["update_interval"] = interval
        try:
            closing = "" if args.no_closing_rs else "\x1e"
            sys.stdout.write("\x1e" + json.dumps(snapshot, indent=1) + "\n" + closing)
            sys.stdout.flush()
        except BrokenPipeError:
            return
        time.sleep(args.interval)


if __name__ == "__main__":
    main()
