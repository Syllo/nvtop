#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Runs nvtop-aggregate against fake sources, as nvtop --replay would read it."""

import fcntl
import json
import os
import pty
import select
import shlex
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time
import unittest

AGGREGATE = None
# nvtop, to show the merged snapshots with --replay; the tests that need it
# are skipped without it
NVTOP = None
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
    """The complete snapshots of a JSON text sequence (RFC 7464), each ended
    by an RS, and what follows the last RS"""
    parts = data.split(b"\x1e")
    return [part for part in parts[:-1] if part.strip()], parts[-1]


class Aggregate:
    """An nvtop-aggregate running in the background, with its log."""

    def __init__(self, sources, options=(), terminal=False):
        self.directory = tempfile.TemporaryDirectory()
        self.log = os.path.join(self.directory.name, "aggregate.log")
        # With a terminal of its own, as when run from one
        self.terminal = pty.openpty() if terminal else None

        def take_terminal():
            os.setsid()
            fcntl.ioctl(self.terminal[1], termios.TIOCSCTTY, 0)

        self.process = subprocess.Popen(
            [AGGREGATE, "--log", self.log, *options, *sources],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            preexec_fn=take_terminal if terminal else None,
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
        if self.terminal:
            for fd in self.terminal:
                os.close(fd)
        self.directory.cleanup()
        return status


def names(snapshot):
    return [device["device_name"] for device in snapshot["devices"]]


def util_of(snapshot, name):
    for device in snapshot["devices"]:
        if device["device_name"] == name:
            return device.get("gpu_util")
    return "absent"


class AggregatorTests(unittest.TestCase):
    def tearDown(self):
        # What a failed test left running, the aggregators included, which
        # the tag is an argument of: the next tests do not fail for it
        subprocess.run(["pkill", "-KILL", "-f", "--", "--tag " + TAG])

    def test_replay_shows_the_sources(self):
        """nvtop --replay shows the devices of all the sources of the merged
        stream, read from a pipe, the keys from the terminal. Quitting it ends
        the aggregator and its sources."""
        if not NVTOP:
            self.skipTest("needs nvtop, given with --nvtop")
        with tempfile.TemporaryDirectory() as directory:
            log = os.path.join(directory, "aggregate.log")
            pipeline = "%s --log %s %s %s | %s -R -" % (
                shlex.quote(AGGREGATE), shlex.quote(log), shlex.quote(fake("--host", "alpha")),
                shlex.quote(fake("--host", "beta")), shlex.quote(NVTOP))
            master, slave = pty.openpty()
            fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 50, 160, 0, 0))

            def take_terminal():
                os.setsid()
                fcntl.ioctl(slave, termios.TIOCSCTTY, 0)

            process = subprocess.Popen(["sh", "-c", pipeline], stdin=subprocess.DEVNULL, stdout=slave, stderr=slave,
                                       preexec_fn=take_terminal,
                                       env={**os.environ, "TERM": "xterm-256color", "XDG_CONFIG_HOME": directory})
            os.close(slave)
            # The terminal is read until the pipeline exits: on macOS, a
            # process that exits with output left to read is reaped once it
            # is read. A read never waits, which one may on macOS once the
            # terminal has no other end, which select reports readable.
            os.set_blocking(master, False)
            screen = b""

            def read_until(done, timeout=10):
                nonlocal screen
                deadline = time.monotonic() + timeout
                while not done() and time.monotonic() < deadline:
                    if select.select([master], [], [], 0.1)[0]:
                        try:
                            screen += os.read(master, 65536)
                        except BlockingIOError:
                            pass
                        except OSError:
                            # No other end left
                            time.sleep(0.1)
                return done()

            def report():
                with open(log) if os.path.exists(log) else open(os.devnull) as text:
                    return "status %r, log %r, screen %r" % (process.poll(), text.read(), screen[-2000:])

            try:
                shown = read_until(lambda: (b"GPU @alpha" in screen and b"GPU @beta" in screen) or
                                   process.poll() is not None)
                self.assertTrue(shown and b"GPU @alpha" in screen and b"GPU @beta" in screen, report())
                os.write(master, b"q")
                self.assertTrue(read_until(lambda: process.poll() is not None), report())
                self.assertEqual(process.returncode, 0, report())
            finally:
                # The pipeline leads a session: nvtop and the aggregator too
                if process.poll() is None:
                    os.killpg(process.pid, signal.SIGKILL)
                    read_until(lambda: process.poll() is not None)
                os.close(master)
            self.assertEqual(sources_left(), "")

    def test_same_host(self):
        """Two sources of one host, with the same GPU at the same address and
        the same PID, are told apart by their index"""
        aggregate = Aggregate([fake("--host", "h"), fake("--host", "h")])
        snapshot = aggregate.read(lambda s: len(s["devices"]) == 2)
        self.assertNotIn("host", snapshot)
        self.assertEqual(names(snapshot), ["GPU @h#1", "GPU @h#2"])
        self.assertEqual([d["processes"][0]["pid"] for d in snapshot["devices"]], [7, 7])
        self.assertEqual(aggregate.stop(), 0)
        self.assertEqual(sources_left(), "")

    def test_host_named_like_a_label(self):
        """A host named like the label of a source of another host does not
        give two sources the same label"""
        aggregate = Aggregate([fake("--host", "h#3"), fake("--host", "h"), fake("--host", "h")])
        snapshot = aggregate.read(lambda s: len(s["devices"]) == 3)
        self.assertEqual(names(snapshot), ["GPU @h#3", "GPU @h#2", "GPU @h#3#3"])
        self.assertEqual(aggregate.stop(), 0)

    def test_too_many_devices(self):
        """The log tells when nvtop cannot show all the devices"""
        aggregate = Aggregate([fake("--host", host, "--devices", "33") for host in ("a", "b")])
        aggregate.read(lambda s: len(s["devices"]) == 66)
        self.assertIn("the sources have 66 devices, nvtop shows the first 64", aggregate.wait_log("nvtop shows"))
        self.assertEqual(aggregate.stop(), 0)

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
        aggregate.read(lambda s: util_of(s, "GPU @a") == 40 and util_of(s, "GPU @b") == 40)
        stalled = aggregate.read(lambda s: util_of(s, "GPU @a") is None)
        self.assertEqual(util_of(stalled, "GPU @b"), 40)
        self.assertEqual(stalled["devices"][0]["processes"], [])
        # b keeps updating meanwhile: more snapshots come while a is stalled
        count = len(aggregate.snapshots)
        aggregate.read(lambda s: util_of(s, "GPU @a") == 40)
        self.assertGreater(len(aggregate.snapshots), count)
        aggregate.stop()

    def test_garbage_stopped(self):
        """A source that sends no JSON text sequence is given up at once"""
        aggregate = Aggregate(["yes hello", fake("--host", "b")])
        aggregate.read(lambda s: names(s) == ["GPU @b"])
        log = aggregate.wait_log("giving up")
        self.assertIn("source 1 (yes hello): sends no JSON text sequence (RFC 7464), as nvtop -l writes: giving up",
                      log)
        aggregate.read(lambda s: util_of(s, "GPU @b") == 40)
        aggregate.stop()

    def test_invalid_stopped(self):
        """Invalid updates in a row stop the source"""
        invalid = "while :; do printf '\\036{}\\n\\036'; sleep 0.05; done"
        aggregate = Aggregate([invalid, fake("--host", "b")], ["--max-failures", "3"])
        aggregate.read(lambda s: names(s) == ["GPU @b"])
        log = aggregate.wait_log("giving up")
        self.assertIn("source 1 (%s): 3 invalid updates in a row, giving up" % invalid, log)
        aggregate.read(lambda s: util_of(s, "GPU @b") == 40)
        aggregate.stop()

    def test_cut_short_at_end(self):
        """An update cut short by the end of a run is no failure"""
        cut = "printf '\\036{\"nvtop_snapshot_format_version\": 1, \"dev'"
        aggregate = Aggregate([cut], ["--max-failures", "1", "--retry-for", "1.5"])
        # Nothing to show
        self.assertEqual(aggregate.process.wait(timeout=10), 1)
        log = aggregate.log_text()
        self.assertIn("no valid update for 1s, giving up", log)
        self.assertNotIn("invalid", log)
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
        aggregate.read(lambda s: util_of(s, "GPU @a") == 40)
        log = aggregate.wait_log(": back")
        self.assertIn("exited with status 0, retrying", log)
        self.assertIn(": back", log)
        aggregate.stop()

    def test_retry_for(self):
        aggregate = Aggregate(["false"], ["--retry-for", "1.5"])
        status = aggregate.process.wait(timeout=10)
        # The sources ended without a valid update: nothing to show
        self.assertEqual(status, 1)
        self.assertIn("no valid update for 1s, giving up", aggregate.log_text())
        self.assertIn("no source sent a valid snapshot", aggregate.log_text())
        aggregate.stop()
        # Shorter than a millisecond, it is no 0, which retries forever
        aggregate = Aggregate(["false"], ["--retry-for", "0.0001"])
        self.assertEqual(aggregate.process.wait(timeout=10), 1)
        self.assertIn("giving up", aggregate.log_text())
        aggregate.stop()

    def test_files_end(self):
        """With files only, the aggregator ends with them, and their devices
        are left without readings, once the last update of each was written
        with its readings"""
        with tempfile.TemporaryDirectory() as directory:
            paths = []
            # b written like jq --seq, without the RS after its one snapshot:
            # only the end of the file ends it
            for host, writer in (("a", ("--count", "3")), ("b", ("--count", "1", "--no-closing-rs"))):
                path = os.path.join(directory, host)
                subprocess.run(fake("--host", host, "--interval", "0", *writer) + " > " + shlex.quote(path),
                               shell=True, check=True)
                paths.append("@" + path)
            aggregate = Aggregate(paths)
            self.assertEqual(aggregate.process.wait(timeout=10), 0)
            aggregate.read_all()
            last = aggregate.snapshots[-1]
            self.assertEqual(names(last), ["GPU @a", "GPU @b"])
            # b had a single update
            self.assertTrue(any(util_of(s, "GPU @b") == 40 for s in aggregate.snapshots))
            self.assertEqual(["gpu_util" in d for d in last["devices"]], [False, False])
            aggregate.stop()

    def test_files_paced(self):
        """Recordings are replayed together at the pace they were written,
        rather than read at once"""
        with tempfile.TemporaryDirectory() as directory:
            paths = []
            for host in ("a", "b"):
                path = os.path.join(directory, host)
                subprocess.run(fake("--host", host, "--interval", "0", "--count", "4", "--time-step", "300") + " > " +
                               shlex.quote(path), shell=True, check=True)
                paths.append("@" + path)
            start = time.monotonic()
            aggregate = Aggregate(paths)
            both = aggregate.read(lambda s: [util_of(s, name) for name in ("GPU @a", "GPU @b")] == [40, 40])
            self.assertEqual(names(both), ["GPU @a", "GPU @b"])
            # Timed by the aggregator
            self.assertIsInstance(both.get("time"), int)
            self.assertIsInstance(both.get("unix_time"), int)
            self.assertEqual(aggregate.process.wait(timeout=10), 0)
            self.assertGreaterEqual(time.monotonic() - start, 0.9)
            aggregate.stop()

    def test_interval_of_the_fastest(self):
        """The aggregator writes as often as its fastest source, and tells
        it"""
        aggregate = Aggregate([fake("--host", "a", "--interval", "0.2"), fake("--host", "b", "--interval", "0.5")])
        snapshot = aggregate.read(lambda s: len(s["devices"]) == 2)
        self.assertEqual(snapshot.get("update_interval"), 200)
        self.assertEqual(aggregate.stop(), 0)
        # A source that ended does not count
        with tempfile.TemporaryDirectory() as directory:
            ended = os.path.join(directory, "a")
            subprocess.run(fake("--host", "a", "--interval", "0", "--count", "1", "--update-interval", "100") + " > " +
                           shlex.quote(ended), shell=True, check=True)
            aggregate = Aggregate(["@" + ended, fake("--host", "b", "--interval", "0.5", "--update-interval", "500")])
            aggregate.read(lambda s: util_of(s, "GPU @a") is None and util_of(s, "GPU @b") == 40)
            self.assertEqual(aggregate.read(lambda s: True).get("update_interval"), 500)
            self.assertEqual(aggregate.stop(), 0)
        # An interval nvtop would not follow is ignored
        aggregate = Aggregate([fake("--host", "a", "--interval", "0.2", "--update-interval", "10")])
        self.assertEqual(aggregate.read(lambda s: True).get("update_interval"), 1000)
        self.assertEqual(aggregate.stop(), 0)

    def test_sources_out_of_phase(self):
        """Sources that update at other times do not make the snapshots come
        more often than they tell: the updates of the slower ones wait for the
        next write"""
        for first, second, told in ((("--interval", "0.5"), ("--interval", "0.5"), 500),
                                    (("--interval", "0.333", "--update-interval", "333"), ("--interval", "0.5"), 333)):
            aggregate = Aggregate([fake("--host", "a", *first), "sleep 0.25; exec " + fake("--host", "b", *second)])
            aggregate.read(lambda s: len(s["devices"]) == 2)
            snapshots = [aggregate.read(lambda s: True) for _ in range(8)]
            self.assertEqual({s.get("update_interval") for s in snapshots}, {told})
            gaps = [b["time"] - a["time"] for a, b in zip(snapshots, snapshots[1:])]
            # A time stamped late, the process not running on a loaded machine,
            # makes the next gap that much shorter: writes on the updates of
            # each source would make gaps of half the interval or less
            self.assertGreaterEqual(min(gaps), told * 0.9, gaps)
            self.assertLess(sum(gaps) / len(gaps), told * 1.3, gaps)
            self.assertEqual(aggregate.stop(), 0)

    def test_no_terminal(self):
        """The commands run without the terminal of the aggregator: one that
        would ask for a password fails rather than waits stopped for it"""
        aggregate = Aggregate(["if (: </dev/tty) 2>/dev/null; then exit 1; fi; exec " + fake("--host", "a")],
                              terminal=True)
        self.assertEqual(names(aggregate.read(lambda s: len(s["devices"]) == 1)), ["GPU @a"])
        self.assertEqual(aggregate.stop(), 0)
        self.assertEqual(sources_left(), "")

    def test_slow_source_does_not_hold_back(self):
        """A source that writes every 30 seconds holds back neither the first
        output, due at the timeout, nor a faster source that joins later"""
        start = time.monotonic()
        aggregate = Aggregate([fake("--host", "a", "--interval", "30", "--update-interval", "30000"),
                               "sleep 2; " + fake("--host", "b", "--interval", "0.2", "--update-interval", "200")],
                              ["--timeout", "2.5"])
        both = aggregate.read(lambda s: len(s["devices"]) == 2, timeout=6)
        self.assertLess(time.monotonic() - start, 4)
        self.assertEqual(names(both), ["GPU @a", "GPU @b"])
        self.assertEqual(both.get("update_interval"), 200)
        self.assertEqual(aggregate.stop(), 0)
        self.assertEqual(sources_left(), "")

    def test_end_keeps_the_interval(self):
        """Once the sources ended, their last readings, then the snapshot
        without them, are written at their interval: not every second, as
        when no source tells it"""
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "a")
            subprocess.run(fake("--host", "a", "--interval", "0", "--count", "4", "--time-step", "100",
                                "--update-interval", "100") + " > " + shlex.quote(path), shell=True, check=True)
            start = time.monotonic()
            aggregate = Aggregate(["@" + path])
            aggregate.read_all()
            # 0.3 s of updates, then the two last writes
            self.assertLess(time.monotonic() - start, 1.2)
            self.assertEqual([util_of(s, "GPU @a") for s in aggregate.snapshots][-2:], [40, None])
            self.assertEqual(aggregate.stop(), 0)
            # Also a source that ended before it was seen updating: its only
            # update, then the snapshot without its readings
            subprocess.run(fake("--host", "a", "--interval", "0", "--count", "1", "--update-interval", "100") + " > " +
                           shlex.quote(path), shell=True, check=True)
            start = time.monotonic()
            aggregate = Aggregate(["@" + path])
            aggregate.read_all()
            self.assertLess(time.monotonic() - start, 0.7)
            self.assertEqual([util_of(s, "GPU @a") for s in aggregate.snapshots], [40, None])
            self.assertEqual(aggregate.stop(), 0)

    def test_file_gap(self):
        """A recording appended to another long after it is not waited out"""
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "a")
            subprocess.run(fake("--host", "a", "--interval", "0", "--count", "4", "--time-step", "100",
                                "--update-interval", "100", "--jump-after", "2", "--jump", "600000") + " > " +
                           shlex.quote(path), shell=True, check=True)
            start = time.monotonic()
            aggregate = Aggregate(["@" + path])
            self.assertEqual(aggregate.process.wait(timeout=10), 0)
            self.assertLess(time.monotonic() - start, 5)
            aggregate.stop()

    def test_fast_clock(self):
        """A live source whose clock runs fast does not fall behind"""
        with tempfile.TemporaryDirectory() as directory:
            fifo = os.path.join(directory, "a")
            os.mkfifo(fifo)
            writer = subprocess.Popen(fake("--host", "a", "--count", "20", "--time-rate", "2") + " > " +
                                      shlex.quote(fifo), shell=True)
            start = time.monotonic()
            aggregate = Aggregate(["@" + fifo])
            self.assertEqual(aggregate.process.wait(timeout=10), 0)
            # 2 s of updates, which would take 4 s if held for their times
            self.assertLess(time.monotonic() - start, 3.5)
            aggregate.stop()
            writer.wait(timeout=10)

    def test_stopped_while_writing(self):
        """Stopped while its reader does not read, the aggregator ends without
        an error"""
        aggregate = Aggregate([fake("--host", "a", "--devices", "33", "--interval", "0.05")])
        # Not read: the pipe fills up and the aggregator waits to write
        time.sleep(2)
        aggregate.process.send_signal(signal.SIGTERM)
        status = aggregate.process.wait(timeout=10)
        self.assertNotIn("cannot write", aggregate.log_text())
        aggregate.stop()
        self.assertEqual(status, 0)
        self.assertEqual(sources_left(), "")

    def test_stopped_while_writing_part(self):
        """Stopped while a write waits for the reader after writing part of a
        snapshot, the aggregator ends: the reader reads a little, then no more"""
        aggregate = Aggregate([fake("--host", "a", "--devices", "33", "--interval", "0.05")])
        time.sleep(1.5)
        # Room for part of the snapshot being written
        os.set_blocking(aggregate.process.stdout.fileno(), True)
        aggregate.process.stdout.raw.read(6000)
        time.sleep(0.5)
        aggregate.process.send_signal(signal.SIGTERM)
        status = aggregate.process.wait(timeout=10)
        self.assertNotIn("cannot write", aggregate.log_text())
        aggregate.stop()
        self.assertEqual(status, 0)
        self.assertEqual(sources_left(), "")

    def test_last_readings_slow_reader(self):
        """The last readings of a source that ends are written, also while
        the reader is too slow for all the snapshots, for less than the
        timeout or more"""
        for options in ((), ("--timeout", "1")):
            with self.subTest(options=options), tempfile.TemporaryDirectory() as directory:
                # Snapshots longer than the pipe holds, so that writing them
                # waits
                busy = os.path.join(directory, "a")
                subprocess.run(fake("--host", "a", "--devices", "33", "--count", "30", "--interval", "0.1") + " > " +
                               shlex.quote(busy), shell=True, check=True)
                ending = os.path.join(directory, "b")
                os.mkfifo(ending)

                def update(util):
                    return subprocess.run(fake("--host", "b", "--util", str(util), "--count", "1", "--interval", "0"),
                                          shell=True, check=True, capture_output=True).stdout

                aggregate = Aggregate(["@" + busy, "@" + ending], options)
                with open(ending, "wb") as writer:
                    writer.write(update(40))
                    writer.flush()
                    time.sleep(2)
                    writer.write(update(77))
                # Not read for a while
                time.sleep(1.5)
                aggregate.read_all(timeout=20)
                utils = [util_of(s, "GPU @b") for s in aggregate.snapshots]
                self.assertIn(77, utils)
                # Then shown without readings
                self.assertIsNone(utils[-1])
                self.assertEqual(aggregate.stop(), 0)

    def test_reader_gone_while_silent(self):
        """When nvtop exits while there is nothing to write, the aggregator
        stops with the commands it started all the same"""
        # Silent: no snapshot comes, so that nothing is written
        silent = "sleep 30; : --tag " + TAG
        pipeline = "%s --log /dev/null %s | true" % (shlex.quote(AGGREGATE), shlex.quote(silent))
        start = time.monotonic()
        self.assertEqual(subprocess.run(pipeline, shell=True, timeout=10).returncode, 0)
        self.assertLess(time.monotonic() - start, 5)
        self.assertEqual(sources_left(), "")

    def test_command_goes_on(self):
        """A command whose output ended, but that goes on and does not stop,
        is killed: the source ends, or starts it again"""
        lingering = "trap '' TERM; exec >&-; sleep 30; : --tag " + TAG
        aggregate = Aggregate([lingering], ["--retry-for", "1"])
        # Without a valid update: nothing to show
        self.assertEqual(aggregate.process.wait(timeout=10), 1)
        log = aggregate.log_text()
        self.assertIn("its output ended, but it goes on: stopping it", log)
        self.assertIn("it does not stop: killing it", log)
        aggregate.stop()
        self.assertEqual(sources_left(), "")

    def test_slow_source(self):
        """A source that writes less often than the timeout keeps its
        readings between two updates, for up to three of its intervals"""
        aggregate = Aggregate([fake("--host", "a", "--interval", "1.5")], ["--timeout", "1"])
        aggregate.read(lambda s: util_of(s, "GPU @a") == 40)
        time.sleep(2.5)
        aggregate._receive()
        self.assertTrue(all(util_of(s, "GPU @a") == 40 for s in aggregate.snapshots))
        self.assertEqual(aggregate.stop(), 0)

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

    def test_stopped_command_does_not_stop(self):
        """A command that does not stop with the aggregator, and still holds
        its output, is killed"""
        # The fake source would die writing to the aggregator gone: sh, which
        # holds the output, stays
        aggregate = Aggregate(["trap '' TERM; " + fake("--host", "a", "--count", "1") + "; sleep 30"])
        aggregate.read(lambda s: util_of(s, "GPU @a") == 40)
        start = time.monotonic()
        self.assertEqual(aggregate.stop(), 0)
        self.assertLess(time.monotonic() - start, 5)
        self.assertEqual(sources_left(), "")

    def test_stopped_command_leaves_a_process(self):
        """What a command started and left running, once the command itself
        stopped, is killed too"""
        # In the background, not holding the output: the shell stops, the
        # subshell does not
        lingering = "(trap '' TERM; sleep 30; :) > /dev/null & " + fake("--host", "a")
        aggregate = Aggregate([lingering])
        aggregate.read(lambda s: util_of(s, "GPU @a") == 40)
        start = time.monotonic()
        self.assertEqual(aggregate.stop(), 0)
        self.assertLess(time.monotonic() - start, 5)
        self.assertEqual(sources_left(), "")

    def test_exited_command_leaves_a_process(self):
        """What a command started and left running is killed when the command
        exits by itself, while the aggregator goes on"""
        marker = TAG + " lingering"
        # Not started again: it sent no valid snapshot for longer than
        # --retry-for
        lingering = "(trap '' TERM; sleep 30; :) > /dev/null & sleep 0.5; exit 3 # --tag " + marker
        aggregate = Aggregate([lingering, fake("--host", "b")], ["--retry-for", "0.1"])
        aggregate.read(lambda s: util_of(s, "GPU @b") == 40)
        self.assertIn("giving up", aggregate.wait_log("giving up"))
        deadline = time.monotonic() + 3
        # Not the aggregator, whose command line holds the source
        while subprocess.run(["pgrep", "-f", "^sh -c .*" + marker], capture_output=True).returncode == 0:
            self.assertLess(time.monotonic(), deadline, "the process left running was not killed")
            time.sleep(0.1)
        self.assertIsNone(aggregate.process.poll())
        self.assertEqual(aggregate.stop(), 0)

    def test_rejected_command_leaves_a_process(self):
        """What a command started and left running is killed too when the
        command is stopped for sending no JSON text sequence"""
        # The shell dies of the SIGTERM, the subshell, once it ignores it, does
        # not
        lingering = "(trap '' TERM; sleep 30; :) > /dev/null & sleep 0.5; printf garbage; sleep 30 # --tag " + TAG
        aggregate = Aggregate([lingering])
        self.assertEqual(aggregate.process.wait(timeout=10), 1)
        self.assertIn("sends no JSON text sequence", aggregate.log_text())
        aggregate.stop()
        self.assertEqual(sources_left(), "")

    def write_config(self, directory, text):
        path = os.path.join(directory, "aggregate.ini")
        with open(path, "w") as config:
            config.write(text)
        return path

    def test_config_file(self):
        """The sources and options of a configuration file are used. Those of
        the command line replace them."""
        with tempfile.TemporaryDirectory() as directory:
            # A " ;" in a command is no comment, nor an indented line a
            # continuation
            path = self.write_config(directory, "; The machines\n[Sources]\nSource = %s\n  Source = sleep 0 ; %s\n"
                                     "\n[Options]\nTimeout = 1\nRetryFor = 0\n" % (fake("--host", "a"), fake("--host", "b")))
            aggregate = Aggregate([], ["--config", path])
            snapshot = aggregate.read(lambda s: len(s["devices"]) == 2)
            self.assertEqual(sorted(names(snapshot)), ["GPU @a", "GPU @b"])
            self.assertEqual(aggregate.stop(), 0)
            aggregate = Aggregate([fake("--host", "c")], ["--config", path])
            aggregate.read(lambda s: names(s) == ["GPU @c"])
            time.sleep(1)
            aggregate._receive()
            self.assertTrue(all(names(s) == ["GPU @c"] for s in aggregate.snapshots))
            self.assertEqual(aggregate.stop(), 0)
        self.assertEqual(sources_left(), "")

    def test_option_errors_point_to_help(self):
        for arguments, message in (
            (["--bogus"], "nvtop-aggregate: unrecognized option '--bogus'"),
            (["-vz"], "nvtop-aggregate version"),
            (["-z"], "nvtop-aggregate: unrecognized option '-z'"),
            (["-t"], "nvtop-aggregate: option '-t' requires an argument"),
            (["--log"], "nvtop-aggregate: option '--log' requires an argument"),
            (["--save-config=x"], "nvtop-aggregate: option '--save-config' takes no argument"),
        ):
            with self.subTest(arguments=arguments):
                result = subprocess.run([AGGREGATE, *arguments], capture_output=True, text=True, timeout=10)
                if arguments == ["-vz"]:
                    # -v acts before the next letter is read
                    self.assertEqual(result.returncode, 0)
                    self.assertIn(message, result.stdout)
                    continue
                self.assertEqual(result.returncode, 1)
                self.assertIn(message, result.stderr)
                self.assertIn("Try nvtop-aggregate --help", result.stderr)

    def test_config_errors(self):
        """A configuration file that cannot be read stops the aggregator,
        telling where"""
        with tempfile.TemporaryDirectory() as directory:
            cases = [
                ("[Options]\nTimeout = 1\nTimeot = 1\n", ":3: unknown key Timeot in section [Options]"),
                ("[Options]\nTimeout = soon\n", ':2: invalid Timeout "soon"'),
                ("[Sources]\nssh a nvtop -l\n", ":2: not KEY = VALUE"),
                # 4096 bytes are read, the next line telling it, 4097 are not
                ("[Sources]\nSource = " + "x" * (4096 - 9) + "\n[Options]\nTimeot = 1\n", ":4: unknown key Timeot"),
                ("[Sources]\nSource = " + "x" * (4097 - 9) + "\n", ":2: not KEY = VALUE nor [SECTION], or longer than 4096 bytes"),
                ("[Option]\n", ":1: unknown section [Option]"),
                ("[Sources]\n" + "Source = true\n" * 65, ":66: too many sources, the most is 64"),
            ]
            for text, message in cases:
                with self.subTest(text=text[:40]):
                    path = self.write_config(directory, text)
                    result = subprocess.run([AGGREGATE, "--config", path, "true"], capture_output=True, text=True,
                                            timeout=10)
                    self.assertEqual(result.returncode, 1)
                    self.assertIn(path + message, result.stderr)
            # A file given that does not exist, or that is no file: a named
            # pipe is refused without waiting for a writer
            fifo = os.path.join(directory, "fifo")
            os.mkfifo(fifo)
            for path, message in ((os.path.join(directory, "none.ini"), "none.ini: No such file or directory"),
                                  (directory, directory + ": not a file"), (fifo, fifo + ": not a file"),
                                  ("", "no configuration file")):
                with self.subTest(path=path):
                    result = subprocess.run([AGGREGATE, "--config", path, "true"], capture_output=True, text=True,
                                            timeout=10)
                    self.assertEqual(result.returncode, 1)
                    self.assertIn(message, result.stderr)
            # The log of the file
            path = self.write_config(directory, "[Sources]\nSource = @%s/none\n[Options]\nLog = %s/file.log\n"
                                     % (directory, directory))
            result = subprocess.run([AGGREGATE, "--config", path], capture_output=True, text=True, timeout=10)
            self.assertEqual(result.returncode, 1)
            with open(os.path.join(directory, "file.log")) as log:
                self.assertIn("cannot open it", log.read())

    def test_save_config(self):
        """--save-config writes the sources and options in effect, then runs
        with them, or exits without a source. The default file is used
        without --config."""
        default = os.path.join(os.environ["XDG_CONFIG_HOME"], "nvtop", "aggregate.ini")
        self.addCleanup(lambda: os.path.exists(default) and os.remove(default))
        aggregate = Aggregate([fake("--host", "a")], ["--save-config", "--timeout", "2"])
        aggregate.read(lambda s: names(s) == ["GPU @a"])
        self.assertEqual(aggregate.stop(), 0)
        with open(default) as config:
            text = config.read()
        self.assertIn("[Sources]\nSource = %s\n" % fake("--host", "a"), text)
        # With the --log the tests give
        self.assertIn("[Options]\nTimeout = 2\nLog = ", text)
        # The defaults are not written
        self.assertNotIn("RetryFor", text)
        # An option saved alone keeps the file's sources, and runs with them
        aggregate = Aggregate([], ["--save-config", "--max-failures", "3"])
        aggregate.read(lambda s: names(s) == ["GPU @a"])
        self.assertEqual(aggregate.stop(), 0)
        with open(default) as config:
            text = config.read()
        self.assertIn("Source = %s\n" % fake("--host", "a"), text)
        self.assertIn("Timeout = 2\nMaxFailures = 3\n", text)
        # Read back without --config
        aggregate = Aggregate([], [])
        aggregate.read(lambda s: names(s) == ["GPU @a"])
        self.assertEqual(aggregate.stop(), 0)
        # Without a source, it only saves
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "options.ini")
            result = subprocess.run([AGGREGATE, "--config", path, "--save-config", "--timeout", "3"],
                                    capture_output=True, text=True, timeout=10)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertIn("saved the configuration to " + path, result.stderr)
            with open(path) as config:
                self.assertIn("[Options]\nTimeout = 3\n", config.read())
        # A source that would not read back the same is refused, as are more
        # sources than are run, the file left as it was
        for sources, message in ((["echo one\necho two"], "cannot save the source"),
                                 (["true\f"], "cannot save the source"),
                                 (["true %d" % i for i in range(65)], "too many sources, the most is 64")):
            with self.subTest(sources=sources[:2]):
                result = subprocess.run([AGGREGATE, "--save-config", *sources], capture_output=True, text=True,
                                        timeout=10)
                self.assertEqual(result.returncode, 1)
                self.assertIn(message, result.stderr)
                with open(default) as config:
                    self.assertEqual(config.read(), text)
        self.assertEqual(os.listdir(os.path.dirname(default)), ["aggregate.ini"])
        self.assertEqual(sources_left(), "")

    def test_save_config_paths(self):
        """A link is kept and its target written, with its permissions.
        Relative paths are saved absolute."""
        with tempfile.TemporaryDirectory() as directory:
            directory = os.path.realpath(directory)
            os.mkdir(os.path.join(directory, "real"))
            target = os.path.join(directory, "real", "a.ini")
            with open(target, "w") as config:
                config.write("[Options]\nTimeout = 1\n")
            os.chmod(target, 0o640)
            link = os.path.join(directory, "link.ini")
            os.symlink(os.path.join("real", "a.ini"), link)
            recording = os.path.join(directory, "recording")
            subprocess.run(fake("--host", "a", "--count", "1", "--interval", "0") + " > " + shlex.quote(recording),
                           shell=True, check=True)
            # Run from the directory, with relative paths: the source ends,
            # and the aggregator with it
            result = subprocess.run([AGGREGATE, "--config", link, "--save-config", "--log", "rel.log", "@recording"],
                                    cwd=directory, capture_output=True, text=True, timeout=10)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertTrue(os.path.islink(link))
            self.assertEqual(os.stat(target).st_mode & 0o777, 0o640)
            with open(target) as config:
                text = config.read()
            self.assertIn("Source = @%s\n" % recording, text)
            self.assertIn("Timeout = 1\nLog = %s\n" % os.path.join(directory, "rel.log"), text)
            self.assertEqual(sorted(os.listdir(os.path.join(directory, "real"))), ["a.ini"])

            def save(path, *options, cwd=directory):
                return subprocess.run([AGGREGATE, "--config", path, "--save-config", "--timeout", "2", *options],
                                      cwd=cwd, capture_output=True, text=True, timeout=10)

            # A new file gets the permissions of the umask, also through a
            # dangling link
            os.symlink("new.ini", os.path.join(directory, "dangling.ini"))
            old_umask = os.umask(0o027)
            try:
                result = save(os.path.join(directory, "dangling.ini"))
            finally:
                os.umask(old_umask)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertTrue(os.path.islink(os.path.join(directory, "dangling.ini")))
            self.assertEqual(os.stat(os.path.join(directory, "new.ini")).st_mode & 0o777, 0o640)
            # Links that go round
            os.symlink("loop2.ini", os.path.join(directory, "loop1.ini"))
            os.symlink("loop1.ini", os.path.join(directory, "loop2.ini"))
            result = save(os.path.join(directory, "loop1.ini"))
            self.assertEqual(result.returncode, 1)
            self.assertIn("loop1.ini: Too many levels of symbolic links", result.stderr)
            # The group of the file is kept, when the user has another
            others = [group for group in os.getgroups() if group != os.getegid()]
            if others:
                os.chown(target, -1, others[0])
                result = save(link)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(os.stat(target).st_gid, others[0])
            # A relative path cannot be made absolute once the current
            # directory is gone
            gone = os.path.join(directory, "gone")
            os.mkdir(gone)
            with open(target) as config:
                text = config.read()
            result = subprocess.run(["sh", "-c", 'cd "$1" && rmdir "$1" && exec "$2" --config "$3" --save-config '
                                     '--log l.log', "sh", gone, AGGREGATE, target], capture_output=True, text=True,
                                    timeout=10)
            self.assertEqual(result.returncode, 1)
            self.assertIn("cannot save the log l.log as an absolute path", result.stderr)
            with open(target) as config:
                self.assertEqual(config.read(), text)

    def test_last_readings_rate_limited(self):
        """The last readings of a source that ends are written, also when the
        next write comes after the timeout: without an update_interval, the
        snapshots of the recording are written every second"""
        with tempfile.TemporaryDirectory() as directory:
            recording = os.path.join(directory, "a")
            for util in (11, 22, 33):
                subprocess.run(fake("--host", "a", "--util", str(util), "--count", "1", "--interval", "0") + " >> " +
                               shlex.quote(recording), shell=True, check=True)
            aggregate = Aggregate(["@" + recording], ["--timeout", "0.5"])
            aggregate.read_all()
            utils = [util_of(s, "GPU @a") for s in aggregate.snapshots]
            self.assertEqual(utils[-2:], [33, None], utils)
            aggregate.stop()


if __name__ == "__main__":
    AGGREGATE = os.path.abspath(sys.argv.pop(1))
    if len(sys.argv) > 2 and sys.argv[1] == "--nvtop":
        NVTOP = os.path.abspath(sys.argv[2])
        del sys.argv[1:3]
    # The default configuration file of the tests, rather than that of the
    # user
    config_home = tempfile.TemporaryDirectory()
    os.environ["XDG_CONFIG_HOME"] = config_home.name
    unittest.main(verbosity=2)
