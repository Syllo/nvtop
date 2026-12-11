#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Runs nvtop-aggregate against fake sources, as nvtop --replay would read it."""

import json
import os
import shlex
import signal
import subprocess
import sys
import tempfile
import time
import unittest

AGGREGATE = None
FAKE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "aggregatorFakeSource.py")
# On the command line of the fake sources of this run
TAG = "nvtop-aggregate-test-%d" % os.getpid()


def fake(*args):
    return " ".join([shlex.quote(sys.executable), "-I", shlex.quote(FAKE), "--tag", TAG] + [shlex.quote(a) for a in args])


def sources_left():
    """The fake sources still running"""
    time.sleep(0.3)
    return subprocess.run(["pgrep", "-f", "--", "--tag " + TAG], capture_output=True, text=True).stdout


def split_snapshots(data):
    """The complete snapshots of data, each starting with a '{' at the start
    of a line, and what follows the last one"""
    starts = [0] if data.startswith(b"{") else []
    index = data.find(b"\n{")
    while index >= 0:
        starts.append(index + 1)
        index = data.find(b"\n{", index + 1)
    if not starts:
        return [], data
    complete = [data[a:b] for a, b in zip(starts, starts[1:])]
    return complete, data[starts[-1] :]


class Aggregate:
    """An nvtop-aggregate running in the background, with its log."""

    def __init__(self, sources, options=()):
        self.directory = tempfile.TemporaryDirectory()
        self.log = os.path.join(self.directory.name, "aggregate.log")
        self.process = subprocess.Popen(
            [AGGREGATE, "--log", self.log, "-d", "1", *options, *sources],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
        )
        os.set_blocking(self.process.stdout.fileno(), False)
        self.data = b""
        self.snapshots = []
        self.read_count = 0

    def _receive(self):
        chunk = self.process.stdout.read()
        if chunk:
            self.data += chunk
        ended = chunk == b"" and self.process.poll() is not None
        complete, self.data = split_snapshots(self.data)
        # Once the aggregator ended, what is left is its last snapshot
        if ended and self.data.strip():
            complete.append(self.data)
            self.data = b""
        self.snapshots += [json.loads(text) for text in complete]
        return ended

    def read(self, until, timeout=10.0):
        """Returns the next snapshot that satisfies until"""
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            ended = self._receive()
            while self.read_count < len(self.snapshots):
                snapshot = self.snapshots[self.read_count]
                self.read_count += 1
                if until(snapshot):
                    return snapshot
            if ended:
                break
            time.sleep(0.02)
        raise AssertionError("no such snapshot; last: %r" % (self.snapshots[-1:],))

    def read_all(self, timeout=10.0):
        """Reads the snapshots until the aggregator ended"""
        deadline = time.monotonic() + timeout
        while not self._receive() and time.monotonic() < deadline:
            time.sleep(0.02)

    def wait_log(self, text, timeout=8.0):
        deadline = time.monotonic() + timeout
        while text not in self.log_text() and time.monotonic() < deadline:
            time.sleep(0.05)
        return self.log_text()

    def log_text(self):
        with open(self.log) as log:
            return log.read()

    def stop(self):
        """Stops the aggregator, and returns its exit status"""
        if self.process.poll() is None:
            self.process.send_signal(signal.SIGTERM)
        status = self.process.wait(timeout=10)
        self.process.stdout.close()
        self.directory.cleanup()
        return status


def names(snapshot):
    return [device["device_name"] for device in snapshot["devices"]]


def util_of(snapshot, name):
    for device in snapshot["devices"]:
        if device["device_name"] == name:
            return device["gpu_util"]
    return "absent"


class AggregatorTests(unittest.TestCase):
    def test_same_host(self):
        """Two sources of one host, with the same GPU at the same address and
        the same PID, are told apart by their index"""
        aggregate = Aggregate([fake("--host", "h"), fake("--host", "h")])
        snapshot = aggregate.read(lambda s: len(s["devices"]) == 2)
        self.assertIsNone(snapshot["host"])
        self.assertEqual(names(snapshot), ["GPU @h#1", "GPU @h#2"])
        self.assertEqual([d["processes"][0]["pid"] for d in snapshot["devices"]], ["7", "7"])
        self.assertEqual(aggregate.stop(), 0)
        self.assertEqual(sources_left(), "")

    def test_no_host(self):
        aggregate = Aggregate([fake()])
        snapshot = aggregate.read(lambda s: len(s["devices"]) == 1)
        self.assertEqual(names(snapshot), ["GPU @aggregator 1"])
        aggregate.stop()

    def test_stall_and_recover(self):
        """A source that stalls past the timeout loses its readings, without
        holding up the other, and gets them back"""
        aggregate = Aggregate(
            [fake("--host", "a", "--pause-after", "3", "--pause", "2.5"), fake("--host", "b")],
            ["--timeout", "1"],
        )
        aggregate.read(lambda s: util_of(s, "GPU @a") == "40%" and util_of(s, "GPU @b") == "40%")
        stalled = aggregate.read(lambda s: util_of(s, "GPU @a") is None)
        self.assertEqual(util_of(stalled, "GPU @b"), "40%")
        self.assertEqual(stalled["devices"][0]["processes"], [])
        # b keeps updating meanwhile: more snapshots come while a is stalled
        count = len(aggregate.snapshots)
        aggregate.read(lambda s: util_of(s, "GPU @a") == "40%")
        self.assertGreater(len(aggregate.snapshots), count)
        aggregate.stop()

    def test_garbage_stopped(self):
        aggregate = Aggregate(["yes hello", fake("--host", "b")], ["--max-failures", "3"])
        aggregate.read(lambda s: names(s) == ["GPU @b"])
        log = aggregate.wait_log("giving up")
        self.assertIn("source 1 (yes hello): 3 invalid updates in a row, giving up", log)
        aggregate.read(lambda s: util_of(s, "GPU @b") == "40%")
        aggregate.stop()

    def test_late_source(self):
        """A source of the same host coming after the first output gets the
        index, and the device already shown keeps its name"""
        aggregate = Aggregate(
            [fake("--host", "h"), "sleep 1.5; " + fake("--host", "h")],
            ["--timeout", "0.5"],
        )
        first = aggregate.read(lambda s: len(s["devices"]) == 1)
        self.assertEqual(names(first), ["GPU @h"])
        both = aggregate.read(lambda s: len(s["devices"]) == 2)
        self.assertEqual(names(both), ["GPU @h", "GPU @h#2"])
        aggregate.stop()

    def test_restart(self):
        """A command that exits is started again"""
        aggregate = Aggregate([fake("--host", "a", "--count", "2")])
        aggregate.read(lambda s: util_of(s, "GPU @a") == "40%")
        log = aggregate.wait_log(": back")
        self.assertIn("exited with status 0, retrying", log)
        self.assertIn(": back", log)
        aggregate.stop()

    def test_retry_for(self):
        aggregate = Aggregate(["false"], ["--retry-for", "1.5"])
        status = aggregate.process.wait(timeout=10)
        self.assertEqual(status, 0)
        self.assertIn("no valid update for 1s, giving up", aggregate.log_text())
        aggregate.stop()

    def test_files_end(self):
        """With files only, the aggregator ends with them, and their devices
        are left without readings"""
        with tempfile.TemporaryDirectory() as directory:
            paths = []
            for host in ("a", "b"):
                path = os.path.join(directory, host + ".json")
                subprocess.run(fake("--host", host, "--count", "3", "--interval", "0") + " > " + shlex.quote(path),
                               shell=True, check=True)
                paths.append("@" + path)
            aggregate = Aggregate(paths)
            self.assertEqual(aggregate.process.wait(timeout=10), 0)
            aggregate.read_all()
            last = aggregate.snapshots[-1]
            self.assertEqual(names(last), ["GPU @a", "GPU @b"])
            self.assertEqual([d["gpu_util"] for d in last["devices"]], [None, None])
            aggregate.stop()

    def test_reader_gone(self):
        """When nvtop exits, the aggregator stops with the commands it started"""
        pipeline = "%s --log /dev/null %s | head -c 1 >/dev/null" % (
            shlex.quote(AGGREGATE),
            shlex.quote(fake("--host", "a")),
        )
        self.assertEqual(subprocess.run(pipeline, shell=True, timeout=10).returncode, 0)
        self.assertEqual(sources_left(), "")

    def test_stopped(self):
        """Stopped by a signal, the aggregator stops the commands it started"""
        aggregate = Aggregate([fake("--host", "a"), "sleep 0.5; " + fake("--host", "b")])
        aggregate.read(lambda s: len(s["devices"]) == 2)
        self.assertEqual(aggregate.stop(), 0)
        self.assertEqual(sources_left(), "")


if __name__ == "__main__":
    AGGREGATE = sys.argv.pop(1)
    unittest.main(verbosity=2)
