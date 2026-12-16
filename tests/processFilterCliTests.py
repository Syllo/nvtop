"""Test CLI parsing and filtered snapshot JSON through nvtop's real main()."""

import json
import os
import signal
import subprocess
import sys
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


if __name__ == "__main__":
    unittest.main()
