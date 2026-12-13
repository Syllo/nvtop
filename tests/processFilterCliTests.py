"""Test the CLI, interactive shortcuts and filtered snapshots through nvtop's real main()."""

import json
import os
import signal
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


NVTOP = sys.argv.pop(1)


class ProcessFilterCliTests(unittest.TestCase):
    def snapshot(self, *arguments):
        result = subprocess.run(
            [NVTOP, "--snapshot", *arguments], capture_output=True, text=True, timeout=5
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        return json.loads(result.stdout)

    def assert_processes(self, snapshot, expected):
        self.assertEqual(len(snapshot), 2)
        pids = [int(process["pid"]) - 900000000
                for device in snapshot for process in device["processes"]]
        self.assertEqual(pids, expected)

    def test_save_shortcuts(self):
        # F2, Right, Enter toggles "Disable color". F2 again returns to the monitor.
        for in_setup in (True, False):
            keys = b"\x1bOQ\x1bOC\n" + (b"" if in_setup else b"\x1bOQ")
            for key, sequence in (("F8", b"\x1b[19~"), ("F12", b"\x1b[24~")):
                with self.subTest(in_setup=in_setup, key=key), tempfile.TemporaryDirectory() as directory:
                    config = Path(directory) / "interface.ini"
                    result = subprocess.run(
                        [NVTOP, "-c", str(config)], input=keys + sequence + b"q",
                        env={**os.environ, "TERM": "xterm-256color", "LINES": "30", "COLUMNS": "80"},
                        capture_output=True, timeout=5,
                    )
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertTrue(config.is_file())
                    self.assertIn("UseColor = false", config.read_text().splitlines())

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
            # Each snapshot ends with a line containing just the closing ']'.
            for _ in range(2):
                lines = []
                while True:
                    line = process.stdout.readline()
                    self.assertTrue(line, "Snapshot loop stopped unexpectedly")
                    lines.append(line)
                    if line == "]\n":
                        break
                snapshot = json.loads("".join(lines))
                self.assert_processes(snapshot, [2, 5, 6])
            process.send_signal(signal.SIGINT)
            _, errors = process.communicate(timeout=5)
            self.assertEqual(process.returncode, 0, errors)
        finally:
            if process.poll() is None:
                process.kill()
            process.communicate(timeout=5)


if __name__ == "__main__":
    unittest.main()
