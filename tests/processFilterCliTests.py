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
                self.assertIn("nvtop: invalid encode/decode hide time", result.stderr)

        for value in ("-1", "0", "0.25"):
            with self.subTest(value=value):
                self.assertEqual(len(self.snapshot("--encode-hide", value)), 2)

    def test_type_and_repeated_type_options(self):
        for arguments, expected in (
            ([], list(range(8))),
            (["--type", "graphics"], [0, 2, 5]),
            (["--type", "compute"], [1, 2]),
            (["--type", "video"], [4, 5]),
            (["--type", "idle"], [7]),
            (["--type", "unknown"], [3, 6]),
            (["--type", "compute,video"], [1, 2, 4, 5]),
            (["--type", "graphics,unknown,graphics"], [0, 2, 3, 5, 6]),
            (["--type", "idle,all"], list(range(8))),
            (["-t", "unknown,idle"], [3, 6, 7]),
            (["--type", "compute", "--type", "all"], list(range(8))),
            (["--type", "graphics", "--type", "compute"], [1, 2]),
            (["--type", "compute", "--type", "graphics"], [0, 2, 5]),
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
            (["--type", "compute", "--hide-user", "root"], [1, 2]),
            (["--type", "compute,unknown", "--hide-user", "root"], [1, 2, 6]),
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
                self.assertIn("nvtop: --hide-user", result.stderr)
                self.assertNotIn("discovery attempted", result.stderr)
                self.assertEqual(result.stdout, "")

    def test_invalid_types_fail_before_gpu_discovery(self):
        for value in ("", ",", "graphics,", ",compute", "graphic", "Graphics", "graphics,,idle", "graphics compute"):
            with self.subTest(value=value):
                result = subprocess.run(
                    [NVTOP, "--type", value], capture_output=True, text=True,
                    env={**os.environ, "NVTOP_TEST_NO_GPUS": "1"}, timeout=5,
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn("nvtop: the process types must be", result.stderr)
                self.assertNotIn("discovery attempted", result.stderr)

    def test_amdgpu_pcie_bw_flag_is_documented(self):
        result = subprocess.run(
            [NVTOP, "--amdgpu-pcie-bw", "--version"], capture_output=True, text=True, timeout=5
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        result = subprocess.run([NVTOP, "--help"], capture_output=True, text=True, timeout=5)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("--amdgpu-pcie-bw", result.stdout)

    def test_sleep_after_takes_seconds_or_never(self):
        for value in ("abc", "-5", "+30", "30s", ""):
            with self.subTest(value=value):
                result = subprocess.run(
                    [NVTOP, "--sleep-after=" + value, "--version"], capture_output=True, text=True, timeout=5
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn("nvtop: --sleep-after requires a number of seconds or never", result.stderr)
        for value in ("never", "1", "30", "99999999999999999999"):
            with self.subTest(value=value):
                self.assertEqual(len(self.snapshot("--sleep-after", value)), 2)
        result = subprocess.run([NVTOP, "--help"], capture_output=True, text=True, timeout=5)
        self.assertIn("--sleep-after=SECONDS", result.stdout)

    def test_missing_filter_values_name_the_option(self):
        for argument, message in (("-t", "nvtop: --type requires"), ("--type", "nvtop: --type requires"),
                                  ("--user", "nvtop: --user requires"), ("-U", "nvtop: --hide-user requires"),
                                  ("--sleep-after", "nvtop: --sleep-after requires")):
            with self.subTest(argument=argument):
                result = subprocess.run(
                    [NVTOP, argument], capture_output=True, text=True,
                    env={**os.environ, "NVTOP_TEST_NO_GPUS": "1"}, timeout=5,
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn(message, result.stderr)
                self.assertNotIn("Unhandled error", result.stderr)

    def test_option_errors_point_to_help(self):
        for arguments, message in (
            (["--bogus"], "nvtop: unrecognized option '--bogus'"),
            (["-pz"], "nvtop: unrecognized option '-z'"),
            (["-c"], "nvtop: option '-c' requires an argument"),
            (["--config-file"], "nvtop: option '--config-file' requires an argument"),
            (["--no-plot=x"], "nvtop: option '--no-plot' takes no argument"),
        ):
            with self.subTest(arguments=arguments):
                result = subprocess.run(
                    [NVTOP, *arguments], capture_output=True, text=True,
                    env={**os.environ, "NVTOP_TEST_NO_GPUS": "1"}, timeout=5,
                )
                self.assertEqual(result.returncode, 1)
                self.assertIn(message, result.stderr)
                self.assertIn("Try nvtop --help", result.stderr)
                self.assertEqual(result.stdout, "")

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
                self.assert_processes(snapshot, [2, 5])
            process.send_signal(signal.SIGINT)
            _, errors = process.communicate(timeout=5)
            self.assertEqual(process.returncode, 0, errors)
        finally:
            if process.poll() is None:
                process.kill()
            process.communicate(timeout=5)


# What ncurses writes to turn the mouse reports of the terminal on
MOUSE_ON = b"\x1b[?1006;1000h"
F2 = b"\x1bOQ"
DOWN = b"\x1bOB"
RIGHT = b"\x1bOC"


class InteractiveTests(unittest.TestCase):
    """The mouse and preference saving of the actual monitor and replay."""

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.config = os.path.join(directory.name, "interface.ini")
        self.initial_config = "[GeneralOption]\nUpdateInterval = 100\n"
        with open(self.config, "w") as config:
            config.write(self.initial_config)

    def read_config(self):
        with open(self.config) as config:
            return config.read()

    def assert_unsaved(self):
        self.assertEqual(self.read_config(), self.initial_config)

    def recording(self, interval=100, join=False):
        """One update, or two with another device joining, without hardware."""
        path = os.path.join(os.path.dirname(self.config), "recording")
        devices = [{"device_name": "Filter test GPU", "pci": "0000:01:00.0", "processes": []}]
        with open(path, "w") as output:
            for count in range(1, 3 if join else 2):
                if count == 2:
                    devices.append({"device_name": "Joined GPU", "pci": "0000:02:00.0", "processes": []})
                output.write("\x1e" + json.dumps({"nvtop_snapshot_format_version": 1, "host": "recording-host",
                                                "update_interval": interval, "devices": devices}) + "\n")
        return path

    def run_interface(self, arguments, keys, *, env=None, expected_returncode=0, wait_for_gpu=True):
        """Sends the keys once the interface is drawn. Returns whether nvtop
        stopped by itself, and what it wrote."""
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 160, 0, 0))
        process = subprocess.Popen(
            [NVTOP, "-c", self.config, *arguments], stdin=slave, stdout=slave, stderr=slave,
            env={**os.environ, "TERM": "xterm-256color", **(env or {})},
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
            if wait_for_gpu:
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
                elif callable(key):
                    key()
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
            if stopped:
                # Drain the final screen restoration and diagnostics even
                # when poll observes the exit before the next pty read.
                read_until(lambda: False, 1)
                self.assertEqual(process.returncode, expected_returncode, output)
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
        # Escape closes the sort window, then the click on F10 quits.
        f10 = 5 * len("F2: Setup   ") + 2
        click = b"\x1b[<0;%d;40M\x1b[<0;%d;40m" % (f10 + 1, f10 + 1)
        stopped, _ = self.run_interface([], [b"\x1b[17~", b"\x1b" + click])
        self.assertTrue(stopped)
        self.assert_unsaved()

    def test_replay_reads_each_click_on_what_it_shows(self):
        # Replay handles the keys waiting at once: the click on F10 after
        # Escape lands on the bar drawn once the sort window is closed
        recording = self.recording(interval=5000)
        # Imported processes omit F9: F10 follows F1, F2, F4 and F6.
        f10 = 4 * len("F2: Setup   ") + 2
        click = b"\x1b[<0;%d;40M\x1b[<0;%d;40m" % (f10 + 1, f10 + 1)
        stopped, _ = self.run_interface(["-R", recording], [b"\x1b[17~", b"\x1b" + click])
        self.assertTrue(stopped)
        self.assert_unsaved()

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
        stopped, output = self.run_interface(["--no-mouse"], [b"q"])
        self.assertTrue(stopped)
        self.assertNotIn(MOUSE_ON, output)
        self.assert_unsaved()

    def test_sleep_after_is_not_saved(self):
        stopped, _ = self.run_interface(["--sleep-after=never"], [b"q"])
        self.assertTrue(stopped)
        self.assert_unsaved()

    def test_no_function_bar_is_not_saved(self):
        stopped, _ = self.run_interface(["--no-function-bar"], [b"q"])
        self.assertTrue(stopped)
        self.assert_unsaved()

    def test_quit_keys_save_setup_preferences(self):
        for quit_key in (b"q", b"\x1b", b"\x1b[21~", signal.SIGINT, signal.SIGQUIT):
            with self.subTest(quit_key=quit_key):
                with open(self.config, "w") as config:
                    config.write(self.initial_config)
                # Toggle color, leave setup, then quit without a save shortcut.
                stopped, output = self.run_interface([], [F2, RIGHT + b"\n", b"\x1b",
                                                          self.assert_unsaved, quit_key])
                self.assertTrue(stopped)
                saved = self.read_config()
                self.assertIn("UseColor = false", saved)
                self.assertIn("when a preference changed", saved)
                self.assertNotIn("F12", saved)
                self.assertNotIn(b"Save Config", output)

    def test_unchanged_preferences_are_not_saved(self):
        # Color toggled twice in setup: nothing to save
        stopped, _ = self.run_interface([], [F2, RIGHT + b"\n\n", b"q"])
        self.assertTrue(stopped)
        self.assert_unsaved()

    def test_f12_does_not_save_in_main_or_setup(self):
        stopped, output = self.run_interface([], [b"\x1b[24~", self.assert_unsaved,
                                                  F2, RIGHT + b"\n", b"\x1b[24~",
                                                  self.assert_unsaved, b"q"])
        self.assertTrue(stopped)
        self.assertIn("UseColor = false", self.read_config())
        self.assertNotIn(b"Save Config", output)

    def test_temporary_overrides_keep_saved_preferences(self):
        self.initial_config += ("MouseSupport = true\nShowHostname = false\n[ProcessListOption]\n"
                                "ShowGraphicalProcesses = true\nShowComputeProcesses = false\n"
                                "FilterUser = root\nHideUsers = demo\n")
        arguments = ["--no-mouse", "-t", "compute", "--user", "demo", "-U", "root"]
        for replay in (False, True):
            with self.subTest(replay=replay):
                with open(self.config, "w") as config:
                    config.write(self.initial_config)
                mode = ["-R", self.recording(interval=5000), "-d", "2"] if replay else []
                stopped, output = self.run_interface([*mode, *arguments], [b"q"],
                                                      env={"NVTOP_HOSTNAME": "temporary-host"})
                self.assertTrue(stopped)
                self.assertNotIn(MOUSE_ON, output)
                self.assert_unsaved()
                # Saved for another change, the configuration keeps its values
                with open(self.config, "w") as config:
                    config.write(self.initial_config)
                stopped, output = self.run_interface([*mode, *arguments], [F2, DOWN + RIGHT + b"\n", b"q"],
                                                      env={"NVTOP_HOSTNAME": "temporary-host"})
                self.assertTrue(stopped)
                saved = self.read_config()
                for setting in ("UseFahrenheit = true", "MouseSupport = true", "ShowHostname = false",
                                "UpdateInterval = 100", "ShowGraphicalProcesses = true",
                                "ShowComputeProcesses = false", "FilterUser = root", "HideUsers = demo",
                                # -t compute hides these for the run only
                                "ShowVideoProcesses = true", "ShowIdleProcesses = true",
                                "ShowUnknownProcesses = true"):
                    self.assertIn(setting, saved)

    def test_setup_changes_replace_temporary_overrides(self):
        # Mouse support in General: turn the --no-mouse value back on, then off.
        stopped, _ = self.run_interface(["--no-mouse"], [F2, RIGHT + DOWN * 6 + b"\n\n", b"q"])
        self.assertTrue(stopped)
        self.assertIn("MouseSupport = false", self.read_config())
        # Hide users in Processes: commit a replacement for the CLI filter.
        stopped, _ = self.run_interface(["-U", "root"], [F2, DOWN * 3 + RIGHT + DOWN * 5 + b"\n",
                                                       b"\x15demo", b"\n", b"q"])
        self.assertTrue(stopped)
        self.assertIn("HideUsers = demo", self.read_config())

    def test_uncommitted_text_is_not_saved(self):
        # SIGINT exits while a draft is being typed; the applied filter stays.
        stopped, _ = self.run_interface([], [F2, DOWN * 3 + RIGHT + DOWN * 5 + b"\n",
                                            b"draft", signal.SIGINT])
        self.assertTrue(stopped)
        self.assert_unsaved()

    def test_replay_keeps_the_local_device_sections(self):
        # The recorded device has the address of a local one: its section is
        # neither applied to it nor replaced by its options
        local_device = ("\n[Device]\nPdev = 0000:01:00.0\nMonitor = true\nShowSystemMemory = false\n"
                        "ShownInfo = temperature\n")
        self.initial_config += local_device
        with open(self.config, "w") as config:
            config.write(self.initial_config)
        stopped, _ = self.run_interface(["-R", self.recording(interval=5000)], [F2, RIGHT + b"\n", b"q"])
        self.assertTrue(stopped)
        saved = self.read_config()
        self.assertIn("UseColor = false", saved)
        self.assertIn("UpdateInterval = 100", saved)
        self.assertEqual(saved.count("[Device]"), 1)
        self.assertTrue(saved.endswith(local_device), saved)

    def test_replay_setup_interval_is_saved(self):
        # Increment the interval from the recording, then quit in setup.
        stopped, _ = self.run_interface(["-R", self.recording(interval=5000)],
                                       [F2, RIGHT + DOWN + b"+", b"q"])
        self.assertTrue(stopped)
        self.assertIn("UpdateInterval = 5100", self.read_config())

    def test_missing_config_is_created_for_a_change(self):
        os.unlink(self.config)
        stopped, _ = self.run_interface([], [b"q"])
        self.assertTrue(stopped)
        self.assertFalse(os.path.exists(self.config))
        stopped, _ = self.run_interface([], [F2, RIGHT + b"\n", b"q"])
        self.assertTrue(stopped)
        self.assertIn("UseColor = false", self.read_config())

    def test_configuration_through_a_link_is_saved_to_its_target(self):
        target = self.config + ".target"
        os.rename(self.config, target)
        os.symlink(target, self.config)
        stopped, _ = self.run_interface([], [F2, RIGHT + b"\n", b"q"])
        self.assertTrue(stopped)
        self.assertTrue(os.path.islink(self.config))
        self.assertIn("UseColor = false", self.read_config())

    def test_link_to_a_missing_file_is_not_written_through(self):
        # Like htop: the link is neither replaced nor followed to create its target
        os.unlink(self.config)
        os.symlink("missing.ini", self.config)
        stopped, output = self.run_interface([], [F2, RIGHT + b"\n", b"q"])
        self.assertTrue(stopped)
        self.assertTrue(os.path.islink(self.config))
        self.assertFalse(os.path.exists(os.path.join(os.path.dirname(self.config), "missing.ini")))
        self.assertNotIn(b"Could not save", output)

    @unittest.skipIf(os.geteuid() == 0, "root may write a read-only file")
    def test_read_only_config_is_left_alone(self):
        os.chmod(self.config, 0o444)
        stopped, output = self.run_interface([], [F2, RIGHT + b"\n", b"q"])
        self.assertTrue(stopped)
        self.assert_unsaved()
        self.assertNotIn(b"Could not save", output)

    def test_backend_error_does_not_save(self):
        stopped, output = self.run_interface([], [], env={"NVTOP_TEST_BACKEND_ERROR": "1"}, expected_returncode=1)
        self.assertTrue(stopped)
        self.assertIn(b"Test backend failed", output)
        self.assert_unsaved()

    def test_replay_startup_error_does_not_save(self):
        for source in (os.path.join(os.path.dirname(self.config), "missing"), self.config):
            with self.subTest(source=source):
                stopped, _ = self.run_interface(["-R", source], [], expected_returncode=1, wait_for_gpu=False)
                self.assertTrue(stopped)
                self.assert_unsaved()

    def test_replay_read_error_does_not_save(self):
        recording = self.recording(interval=50, join=True)
        stopped, output = self.run_interface(["-R", recording], [],
                                             env={"NVTOP_TEST_REPLAY_READ_ERROR": recording}, expected_returncode=1)
        self.assertTrue(stopped)
        self.assertIn(b"Reading the replay failed", output)
        self.assert_unsaved()

    def test_no_devices_does_not_save(self):
        stopped, output = self.run_interface([], [], env={"NVTOP_TEST_NO_GPUS": "1"}, wait_for_gpu=False)
        self.assertTrue(stopped)
        self.assertIn(b"No GPU to monitor", output)
        self.assert_unsaved()

    def test_snapshot_modes_do_not_save(self):
        result = subprocess.run([NVTOP, "-c", self.config, "-s", "-d", "1"],
                                capture_output=True, timeout=5)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_unsaved()
        process = subprocess.Popen([NVTOP, "-c", self.config, "-l", "-d", "1"],
                                   stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        try:
            self.assertTrue(select.select([process.stdout], [], [], 5)[0])
            process.send_signal(signal.SIGINT)
            _, errors = process.communicate(timeout=5)
            self.assertEqual(process.returncode, 0, errors)
            self.assert_unsaved()
        finally:
            if process.poll() is None:
                process.kill()
            process.communicate(timeout=5)

    @unittest.skipIf(os.geteuid() == 0, "root may write in a read-only directory")
    def test_save_failure_is_reported_after_terminal_is_restored(self):
        # The file may be replaced, but not its directory written once started
        directory = os.path.dirname(self.config)
        self.addCleanup(os.chmod, directory, 0o700)
        stopped, output = self.run_interface([], [F2, RIGHT + b"\n", lambda: os.chmod(directory, 0o500), b"q"])
        self.assertTrue(stopped)
        self.assert_unsaved()
        restored = output.find(b"\x1b[?1049l")
        diagnostic = output.find(b"Could not save the configuration")
        self.assertGreaterEqual(restored, 0)
        self.assertGreater(diagnostic, restored)


if __name__ == "__main__":
    unittest.main()
