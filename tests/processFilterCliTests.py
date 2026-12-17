"""Test CLI parsing and filtered snapshot JSON through nvtop's real main()."""

import fcntl
import json
import os
import pty
import select
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time
import unittest


NVTOP = sys.argv.pop(1)


class ProcessFilterCliTests(unittest.TestCase):
    def snapshot(self, *arguments):
        result = subprocess.run(
            [NVTOP, "--snapshot", *arguments], capture_output=True, text=True, timeout=5
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        snapshot = json.loads(result.stdout)
        self.assertEqual(snapshot["nvtop_snapshot_format_version"], 1)
        return snapshot["devices"]

    def assert_processes(self, snapshot, expected):
        self.assertEqual(len(snapshot), 2)
        pids = [int(process["pid"]) - 900000000
                for device in snapshot for process in device["processes"]]
        self.assertEqual(pids, expected)

    def test_encode_hide_requires_a_finite_number(self):
        for value in ("abc", "2seconds", "nan", "inf", "1e999"):
            with self.subTest(value=value):
                result = subprocess.run(
                    [NVTOP, "--encode-hide", value, "--version"],
                    capture_output=True, text=True, timeout=5,
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn("Invalid format for encode/decode hide time", result.stderr)

        for value in ("-1", "0", "0.25"):
            with self.subTest(value=value):
                self.assertEqual(len(self.snapshot("--encode-hide", value)), 2)

    def test_type_and_repeated_type_options(self):
        for arguments, expected in (
            ([], list(range(8))),
            (["--type", "graphics"], [0, 2, 3, 5, 6]),
            (["--type", "compute"], [1, 2, 3, 4, 6, 7]),
            (["--type", "compute", "--type", "all"], list(range(8))),
            (["--type", "graphics", "--type", "compute"], [1, 2, 3, 4, 6, 7]),
            (["--type", "compute", "--type", "graphics"], [0, 2, 3, 5, 6]),
        ):
            with self.subTest(arguments=arguments):
                self.assert_processes(self.snapshot(*arguments), expected)

    def test_users_and_combined_filters(self):
        for arguments, expected in (
            (["--user", "demo"], [1, 2, 7]),
            (["--hide-user", " root , demo "], [5, 6]),
            (["--hide-user", "demo"], [0, 3, 4, 5, 6]),
            (["--hide-user", "root,demo,demon"], [6]),
            (["--hide-user", "root", "--hide-user", " "], list(range(8))),
            (["--type", "graphics", "--user", "demo"], [2]),
            (["--type", "compute", "--hide-user", "root"], [1, 2, 6, 7]),
            (["--user", "missing"], []),
            (["--user", "demo", "--hide-user", "demo"], []),
        ):
            with self.subTest(arguments=arguments):
                self.assert_processes(self.snapshot(*arguments), expected)

    def test_invalid_hidden_users_fail_before_gpu_discovery(self):
        for value in ("root,,demo", ",demo", "demo,", "root demo", "root, ,demo", "x" * 256):
            with self.subTest(value=value):
                result = subprocess.run(
                    [NVTOP, "--hide-user", value], capture_output=True, text=True,
                    env={**os.environ, "NVTOP_TEST_NO_GPUS": "1"}, timeout=5,
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn("Error: --hide-user", result.stderr)
                self.assertNotIn("discovery attempted", result.stderr)
                self.assertEqual(result.stdout, "")

    def test_missing_filter_values_name_the_option(self):
        for argument, message in (("-t", "Error: --type requires"), ("--type", "Error: --type requires"),
                                  ("--user", "Error: --user requires"), ("-U", "Error: --hide-user requires")):
            with self.subTest(argument=argument):
                result = subprocess.run(
                    [NVTOP, argument], capture_output=True, text=True,
                    env={**os.environ, "NVTOP_TEST_NO_GPUS": "1"}, timeout=5,
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn(message, result.stderr)
                self.assertNotIn("Unhandled error", result.stderr)

    def test_maximum_length_and_normalization(self):
        self.assert_processes(self.snapshot("--hide-user", "x" * 255), list(range(8)))
        # Limit normalized output, not surrounding whitespace in the argument.
        self.assert_processes(self.snapshot("--hide-user", " " * 256 + "root"), [1, 2, 5, 6, 7])

    def test_no_processes_still_omits_list(self):
        snapshot = self.snapshot("--no-processes", "--type", "compute")
        for device in snapshot:
            self.assertNotIn("processes", device)

    def test_loop_applies_filters_to_every_snapshot(self):
        process = subprocess.Popen(
            [NVTOP, "--loop", "--type", "graphics", "--hide-user", "root"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        )
        try:
            # A JSON text sequence (RFC 7464): each snapshot is between two
            # record separators, the one after it right after its closing '}'.
            for _ in range(2):
                text = ""
                while not text.endswith("}\n\x1e"):
                    character = process.stdout.read(1)
                    self.assertTrue(character, "Snapshot loop stopped unexpectedly")
                    text += character
                self.assertTrue(text.startswith("\x1e{"))
                snapshot = json.loads(text.strip("\x1e"))["devices"]
                self.assert_processes(snapshot, [2, 5, 6])
            process.send_signal(signal.SIGINT)
            _, errors = process.communicate(timeout=5)
            self.assertEqual(process.returncode, 0, errors)
        finally:
            if process.poll() is None:
                process.kill()
            process.communicate(timeout=5)


# What ncurses writes to turn the mouse reports of the terminal on
MOUSE_ON = b"\x1b[?1006;1000h"


class InteractiveMouseTests(unittest.TestCase):
    """The mouse options of nvtop's interface, through its command line."""

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.config = os.path.join(directory.name, "interface.ini")
        with open(self.config, "w") as config:
            config.write("[GeneralOption]\nShowInfoMessages = false\n")

    def run_interface(self, arguments, keys):
        """Sends the keys once the interface is drawn. Returns whether nvtop
        stopped by itself, and what it wrote."""
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 160, 0, 0))
        process = subprocess.Popen(
            [NVTOP, "-c", self.config, *arguments], stdin=slave, stdout=slave, stderr=slave,
            env={**os.environ, "TERM": "xterm-256color"},
        )
        os.close(slave)
        output = b""

        def read_until(done, seconds):
            nonlocal output
            deadline = time.monotonic() + seconds
            while not done() and time.monotonic() < deadline:
                if select.select([master], [], [], 0.05)[0]:
                    try:
                        output += os.read(master, 65536)
                    except OSError:
                        break
        try:
            read_until(lambda: b"Filter test GPU" in output, 5)
            self.assertIn(b"Filter test GPU", output)
            for key in keys:
                if isinstance(key, signal.Signals):
                    process.send_signal(key)
                    if key == signal.SIGSTOP:
                        deadline = time.monotonic() + 2
                        while process.poll() is None and time.monotonic() < deadline:
                            try:
                                with open(f"/proc/{process.pid}/stat") as stat:
                                    if stat.read().split()[2] == "T":
                                        break
                            except (OSError, IndexError):
                                break
                            time.sleep(0.01)
                    elif key == signal.SIGCONT:
                        read_until(lambda: output.count(MOUSE_ON) >= 2, 2)
                else:
                    os.write(master, key)
                time.sleep(0.2)
            read_until(lambda: process.poll() is not None, 2)
            # Its pty closes as it exits, which ends the reads before it is
            # reaped: wait for it
            try:
                process.wait(timeout=2)
            except subprocess.TimeoutExpired:
                pass
            stopped = process.poll() is not None
        finally:
            if process.poll() is None:
                process.kill()
            process.wait(timeout=5)
            os.close(master)
        return stopped, output

    def test_escape_then_click_quits(self):
        # The click is not an Alt combination with Escape, which stays alone
        stopped, _ = self.run_interface([], [b"\x1b\x1b[<0;5;5M\x1b[<0;5;5m"])
        self.assertTrue(stopped)

    def test_escape_then_click_keeps_the_click(self):
        # F6, then Escape closes the sort window, and the click on F12 in the
        # bar, its last row, saves the configuration. The bar shows F2, F4, F6,
        # F9 and F10 before F12.
        f12 = 4 * len("F2: Setup   ") + len("F10: Quit    ") + 2
        click = b"\x1b[<0;%d;40M\x1b[<0;%d;40m" % (f12 + 1, f12 + 1)
        stopped, _ = self.run_interface([], [b"\x1b[17~", b"\x1b" + click, b"q"])
        self.assertTrue(stopped)
        with open(self.config) as config:
            self.assertIn("MouseSupport = true", config.read())

    def test_replay_reads_each_click_on_what_it_shows(self):
        # Replay handles the keys waiting at once: the click on F12 after
        # Escape lands on the bar drawn once the sort window is closed
        recording = os.path.join(os.path.dirname(self.config), "recording")
        with open(recording, "w") as output:
            process = subprocess.Popen([NVTOP, "--loop", "-d", "1"], stdout=output)
            time.sleep(6)
            process.send_signal(signal.SIGINT)
            process.wait(timeout=5)
        f12 = 4 * len("F2: Setup   ") + len("F10: Quit    ") + 2
        click = b"\x1b[<0;%d;40M\x1b[<0;%d;40m" % (f12 + 1, f12 + 1)
        stopped, _ = self.run_interface(["-R", recording], [b"\x1b[17~", b"\x1b" + click, b"q"])
        self.assertTrue(stopped)
        with open(self.config) as config:
            self.assertIn("MouseSupport = true", config.read())

    def test_mouse_reports(self):
        _, output = self.run_interface([], [b"q"])
        self.assertIn(MOUSE_ON, output)

    def test_mouse_reports_after_continue(self):
        # After a suspend and SIGCONT, the terminal is set up again and nvtop
        # asks it for mouse reports again.
        stopped, output = self.run_interface([], [signal.SIGSTOP, signal.SIGCONT, b"q"])
        self.assertTrue(stopped)
        self.assertGreaterEqual(output.count(MOUSE_ON), 2)

    def test_no_mouse_is_not_saved(self):
        stopped, output = self.run_interface(["--no-mouse"], [b"\x1b[24~", b"q"])  # F12
        self.assertTrue(stopped)
        self.assertNotIn(MOUSE_ON, output)
        with open(self.config) as config:
            self.assertIn("MouseSupport = true", config.read())


if __name__ == "__main__":
    unittest.main()
