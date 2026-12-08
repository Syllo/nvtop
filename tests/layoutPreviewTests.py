"""Exercise the actual preview interface through a pseudo-terminal."""

import errno
import fcntl
import json
import os
import pty
import select
import signal
import struct
import subprocess
import sys
import termios
import time
import unittest


PREVIEW = sys.argv.pop(1)
INTERFACE_TESTS = None
if len(sys.argv) > 2 and sys.argv[1] == "--interface-tests":
    INTERFACE_TESTS = sys.argv[2]
    del sys.argv[1:3]


class PreviewSession:
    def __init__(self, arguments, rows=52, cols=180, executable=PREVIEW):
        self.master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))
        try:
            self.process = subprocess.Popen(
                [executable, *arguments],
                stdin=slave,
                stdout=slave,
                stderr=slave,
                env={**os.environ, "TERM": "xterm-256color"},
            )
        except BaseException:
            os.close(self.master)
            raise
        finally:
            os.close(slave)
        self.output = b""

    def wait_for(self, text):
        deadline = time.monotonic() + 5
        while text not in self.output and time.monotonic() < deadline:
            if select.select([self.master], [], [], 0.05)[0]:
                try:
                    data = os.read(self.master, 65536)
                except OSError as error:
                    if error.errno == errno.EIO:
                        break
                    raise
                if not data:
                    break
                self.output += data
        if text not in self.output:
            raise AssertionError(f"Preview did not display {text!r}: {self.output[-2000:]!r}")

    def send(self, data):
        self.output = b""
        os.write(self.master, data)

    def resize(self, rows, cols):
        self.output = b""
        fcntl.ioctl(self.master, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))
        os.kill(self.process.pid, signal.SIGWINCH)

    def dump_report(self):
        self.send(b"d")
        self.finish()
        # The report must be outside ncurses' alternate screen, on its own
        # complete line, with no escape sequences or subsequent screen output.
        prefix = b"\r\nNVTOP_LAYOUT_REPORT "
        if prefix not in self.output or not self.output.endswith(b"}\r\n"):
            raise AssertionError(f"Report is not a standalone final line: {self.output[-2000:]!r}")
        restored, payload = self.output.rsplit(prefix, 1)
        if b"\x1b[?1049l" not in restored:
            raise AssertionError("Report was printed before restoring the terminal")
        return json.loads(payload.decode("ascii"))

    def finish(self):
        deadline = time.monotonic() + 5
        while time.monotonic() < deadline:
            if not select.select([self.master], [], [], 0.05)[0]:
                if self.process.poll() is not None:
                    break
                continue
            try:
                data = os.read(self.master, 65536)
            except OSError as error:
                if error.errno == errno.EIO:
                    break
                raise
            if not data:
                break
            self.output += data
        self.process.wait(timeout=max(0.1, deadline - time.monotonic()))

    def close(self):
        try:
            if self.process.poll() is None:
                self.send(b"q")
            return self.process.wait(timeout=5)
        finally:
            if self.process.poll() is None:
                self.process.kill()
                self.process.wait()
            os.close(self.master)


class LayoutPreviewTests(unittest.TestCase):
    @unittest.skipUnless(INTERFACE_TESTS, "Interface runtime tests were not built")
    def test_resize_after_setup_closes_rebuilds_once(self):
        session = PreviewSession([], executable=INTERFACE_TESTS)
        try:
            session.finish()
            self.assertEqual(session.process.returncode, 0, session.output[-2000:])
            self.assertIn(b"128 runtime layout checks passed", session.output)
        finally:
            session.close()

    def test_help_and_invalid_arguments(self):
        result = subprocess.run([PREVIEW, "--help"], capture_output=True, check=True)
        self.assertIn(b"--extra-rows", result.stdout)
        self.assertIn(b"Press d to stop", result.stdout)
        self.assertIn(b"--no-headers", result.stdout)
        self.assertIn(b"--no-plot", result.stdout)
        self.assertIn(b"--no-processes", result.stdout)
        for arguments in (
            ["--gpus", "0"],
            ["--gpus", "65"],
            ["--gpus", "-1"],
            ["--gpus", "999999999999999999999999"],
            ["--metrics", "5"],
            ["--metrics", "1,"],
            ["--metrics", "1,,2"],
            ["--metrics", ""],
            ["--metrics", "1,2,3,4,5"],
            ["--extra-rows", "4"],
            ["--sriov-vfs", "64"],
            ["--sriov-vfs", "-1"],
            ["--sriov-vfs", "1,"],
            ["--sriov-vfs", "1,,2"],
            ["--sriov-vfs", "4,x"],
            ["--sriov-vfs", ""],
            ["unexpected"],
        ):
            with self.subTest(arguments=arguments):
                result = subprocess.run([PREVIEW, *arguments], capture_output=True)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(b"Usage:", result.stderr)

    def test_rendering_and_layout_switch(self):
        for arguments, rows, cols in (
            (["--gpus", "1", "--metrics", "1"], 24, 100),
            (["--gpus", "4", "--metrics", "2"], 52, 180),
            (["--gpus", "4", "--metrics", "4"], 30, 180),
            (["--gpus", "4", "--metrics", "0,1,2,4", "--extra-rows", "1"], 44, 180),
            (["--gpus", "6", "--metrics", "1,2,3,4", "--extra-rows", "2"], 56, 240),
            (["--gpus", "6", "--metrics", "4", "--extra-rows", "3"], 60, 240),
            (["--gpus", "8", "--metrics", "0", "--no-processes"], 44, 180),
        ):
            with self.subTest(arguments=arguments):
                session = PreviewSession(arguments, rows, cols)
                try:
                    session.wait_for(b"layout: grouped")
                    self.assertIn(b"Demo GPU", session.output)
                    session.send(b"t")
                    session.wait_for(b"layout: original")
                    session.send(b"t")
                    session.wait_for(b"layout: grouped")
                    # Exercise setup with headers interleaved among the plots.
                    session.send(b"\x1bOQ")  # F2 in xterm.
                    session.wait_for(b"General Options")
                    session.send(b"\x1b")
                    session.wait_for(b"SIMULATED")
                    # F9 and Enter must not open a signal menu for fake PIDs.
                    # Ctrl+L redraws the screen: ncurses need not retransmit an
                    # unchanged footer after an ignored F9 key.
                    session.send(b"\x1b[20~\n\x0c")
                    session.wait_for(b"SIMULATED")
                finally:
                    self.assertEqual(session.close(), 0)

    def test_resizing_and_gpu_selection(self):
        session = PreviewSession(["--gpus", "4", "--extra-rows", "2"], 60, 180)
        try:
            session.wait_for(b"layout: grouped")
            for rows, cols in ((34, 240), (52, 83), (80, 180), (40, 240)):
                session.resize(rows, cols)
                session.wait_for(b"SIMULATED")
            # Open setup, move from General to GPU Select, then unmonitor GPU 0.
            session.send(b"\x1bOQ")
            session.wait_for(b"General Options")
            session.send(b"jjjj")
            session.wait_for(b"Select Monitored GPUs")
            session.send(b"l\n\x1b")
            session.wait_for(b"3 GPUs")
        finally:
            self.assertEqual(session.close(), 0)

    def test_process_filter_in_preview(self):
        session = PreviewSession(["--gpus", "4"])
        try:
            session.wait_for(b"SIMULATED")
            session.send(b"\x1bOS")  # F4 in xterm.
            session.wait_for(b"Enter: Apply")
            query = b"--GPU 2"
            # Apply before checking the complete query: ncurses transmits
            # individual edits as terminal updates, not complete strings.
            session.send(query + b"\n")
            session.wait_for(query)
            session.resize(53, 180)
            session.wait_for(query)
            self.assertIn(b"10004", session.output)
            self.assertIn(b"10005", session.output)
            for pid in (10000, 10001, 10002, 10003, 10006, 10007):
                self.assertNotIn(str(pid).encode(), session.output)

            # Reopen the retained query and resize while editing it.
            session.send(b"/")
            session.wait_for(b"Enter: Apply")
            session.resize(52, 180)
            session.wait_for(b"Enter: Apply")
            self.assertIn(query, session.output)
            self.assertIn(b"10004", session.output)
            self.assertNotIn(b"10000", session.output)

            # The preview's quit, dump and layout shortcuts must be query text.
            session.send(b"\x7f" * len(query) + b"qdt\n")
            session.wait_for(b"qdt")
            self.assertIsNone(session.process.poll())
            session.resize(53, 180)
            session.wait_for(b"qdt")
            self.assertNotIn(b"10004", session.output)

            session.send(b"\x1bOS")
            session.wait_for(b"Enter: Apply")
            session.send(b"\x1b")
            session.wait_for(b"SIMULATED")
            self.assertIsNone(session.process.poll())
            session.resize(52, 180)
            session.wait_for(b"SIMULATED")
            self.assertIn(b"10000", session.output)
            self.assertIn(b"10004", session.output)
            report = session.dump_report()
            self.assertEqual(report["layout"], "grouped")
        finally:
            # A failed assertion can leave the filter consuming q.
            if session.process.poll() is None:
                os.kill(session.process.pid, signal.SIGTERM)
            self.assertEqual(session.close(), 0)

    def test_original_layout_at_start(self):
        session = PreviewSession(["--gpus", "4", "--legacy-layout"])
        try:
            session.wait_for(b"layout: original")
            session.send(b"t")
            session.wait_for(b"layout: grouped")
        finally:
            self.assertEqual(session.close(), 0)

    def test_hidden_users_editor_in_setup(self):
        session = PreviewSession(["--gpus", "4"])

        def open_editor():
            session.send(b"\x1bOQ")
            session.wait_for(b"General Options")
            session.send(b"jjjl")
            session.wait_for(b"Process List Options")
            session.send(b"jjjjjj\n")
            session.wait_for(b"Ctrl+U: Clear")

        try:
            session.wait_for(b"SIMULATED")
            open_editor()
            # All preview shortcuts and menu navigation letters are user text.
            session.send(b" qdt , hjkl , demo \x1b")
            session.wait_for(b"Edit")
            session.send(b"\x1b")
            session.wait_for(b"SIMULATED")
            session.resize(53, 180)
            session.wait_for(b"SIMULATED")
            self.assertNotIn(b"10000", session.output)
            self.assertNotIn(b"10004", session.output)

            open_editor()
            session.send(b"\x15demo,,qdt\x1b")
            session.wait_for(b"Invalid list.")
            session.resize(52, 136)
            session.wait_for(b"Invalid list.")
            self.assertIsNone(session.process.poll())
            session.send(b"\x15demo\x1b")  # Correct the list and apply with Escape.
            session.wait_for(b"Edit")
            session.send(b"\x1b")  # Close setup.
            session.wait_for(b"SIMULATED")
            session.resize(53, 180)
            session.wait_for(b"SIMULATED")
            self.assertNotIn(b"10000", session.output)

            open_editor()
            session.send(b"\x15\x1b")
            session.wait_for(b"Edit")
            session.send(b"\x1b")
            session.wait_for(b"SIMULATED")
            session.resize(52, 180)
            session.wait_for(b"SIMULATED")
            self.assertIn(b"10000", session.output)
            self.assertIn(b"10004", session.output)
            report = session.dump_report()
            self.assertEqual(report["layout"], "grouped")
        finally:
            if session.process.poll() is None:
                os.kill(session.process.pid, signal.SIGTERM)
            self.assertEqual(session.close(), 0)

    def test_terminal_color_replies_before_and_after_resize(self):
        session = PreviewSession(["--gpus", "4", "--metrics", "2"], 52, 83)
        try:
            session.wait_for(b"SIMULATED")
            # Color replies start with Escape and end with either ST or BEL.
            # Their payload must not become quit, dump or layout-switch keys.
            replies = (b"\x1b]10;rgb:ffff/ffff/ffff\x1b\\"
                       b"\x1b]11;rgb:dddd/ffff/ffff\x07"
                       b"\x1b]0;qtd\x1b\\")
            for index, (rows, cols) in enumerate(((52, 83), (30, 136), (52, 83))):
                with self.subTest(rows=rows, cols=cols):
                    if index:
                        session.resize(rows, cols)
                        session.wait_for(b"SIMULATED")
                    session.send(replies + b"\x0c")
                    session.wait_for(b"layout: grouped")
                    self.assertIsNone(session.process.poll())
            report = session.dump_report()
            self.assert_report_geometry(report, 52, 83)
            self.assertEqual(report["layout"], "grouped")
        finally:
            self.assertEqual(session.close(), 0)

    def test_fragmented_terminal_reply_survives_resize(self):
        session = PreviewSession(["--gpus", "4", "--metrics", "2"], 52, 83)
        try:
            session.wait_for(b"SIMULATED")
            session.send(b"\x1b]10;rgb:ffff/")
            # Leave a reply incomplete across multiple input timeouts, then
            # resize while its payload is still arriving.
            time.sleep(0.5)
            self.assertIsNone(session.process.poll())
            session.resize(30, 136)
            session.wait_for(b"SIMULATED")
            session.send(b"dddd/ffff\x1b")
            time.sleep(0.5)
            self.assertIsNone(session.process.poll())
            session.send(b"\\\x0c")
            session.wait_for(b"layout: grouped")
            session.send(b"t")
            session.wait_for(b"layout: original")
            report = session.dump_report()
            self.assert_report_geometry(report, 30, 136)
            self.assertEqual(report["layout"], "original")
        finally:
            self.assertEqual(session.close(), 0)

    def test_terminal_reply_does_not_close_setup(self):
        session = PreviewSession([])
        try:
            session.wait_for(b"SIMULATED")
            session.send(b"\x1bOQ")
            session.wait_for(b"General Options")
            session.send(b"\x1b]10;rgb:dddd/ffff/ffff\x1b\\")
            report = session.dump_report()
            self.assertTrue(report["setup"]["visible"])
        finally:
            self.assertEqual(session.close(), 0)

    def assert_rectangle_inside(self, rectangle, container):
        self.assertGreater(rectangle["width"], 0)
        self.assertGreater(rectangle["height"], 0)
        for position, size in (("x", "width"), ("y", "height")):
            self.assertGreaterEqual(rectangle[position], container[position])
            self.assertLessEqual(rectangle[position] + rectangle[size], container[position] + container[size])

    def assert_report_geometry(self, report, rows, cols, grouped=False):
        self.assertEqual(report["version"], 1)
        self.assertEqual(report["terminal"], {"rows": rows, "cols": cols})
        terminal = {"x": 0, "y": 0, "width": cols, "height": rows}
        occupied = []
        headers = {}
        monitored_ids = []
        for device in report["devices"]:
            self.assertEqual(device["metric_count"], bin(device["metrics_mask"]).count("1"))
            if not device["monitored"]:
                self.assertIsNone(device["header"])
                continue
            monitored_ids.append(device["id"])
            header = device["header"]
            if report.get("headers_hidden", False):
                self.assertIsNone(header)
                continue
            bounds = header["bounds"]
            self.assert_rectangle_inside(bounds, terminal)
            # Headers without SR-IOV functions leave the rows of the others blank
            sriov_rows = report["sriov_header_rows"] if "sriov" in header["fields"] else 0
            self.assertEqual(bounds["height"], 3 + report["extra_header_rows"] + sriov_rows)
            for field in [*header["fields"].values(), *header["extra_info"]]:
                self.assert_rectangle_inside(field, bounds)
            headers[device["id"]] = bounds
            occupied.append(bounds)
        self.assertEqual(monitored_ids, list(range(report["monitored_gpus"])))
        plotted_ids = []
        if report.get("plots_hidden", False):
            self.assertFalse(report["plots"])
        for plot in report["plots"]:
            bounds, inner = plot["bounds"], plot["inner"]
            self.assert_rectangle_inside(bounds, terminal)
            self.assert_rectangle_inside(inner, bounds)
            tick_cols = 3
            top = 1
            self.assertEqual(inner["x"], bounds["x"] + tick_cols + 1)
            self.assertEqual(inner["y"], bounds["y"] + top)
            self.assertEqual(inner["width"], bounds["width"] - tick_cols - 2)
            self.assertEqual(inner["height"], bounds["height"] - top - 1)
            self.assertTrue(plot["device_ids"])
            for device_id in plot["device_ids"]:
                self.assertIn(device_id, monitored_ids)
                self.assertNotIn(device_id, plotted_ids)
                plotted_ids.append(device_id)
                self.assertGreater(report["devices"][device_id]["metric_count"], 0)
            if grouped:
                self.assertEqual(len(plot["device_ids"]), 1)
                header = headers[plot["device_ids"][0]]
                if grouped == "columns":
                    # Headers stacked in a column span the charts below them
                    self.assertLessEqual(header["y"] + header["height"], bounds["y"])
                    self.assertLess(header["x"], bounds["x"] + bounds["width"])
                    self.assertLess(bounds["x"], header["x"] + header["width"])
                else:
                    self.assertEqual(bounds["x"], header["x"])
                    self.assertEqual(bounds["width"], header["width"])
                    self.assertEqual(bounds["y"], header["y"] + header["height"])
            occupied.append(bounds)
        if report["plots"]:
            expected = [d["id"] for d in report["devices"] if d["monitored"] and d["metric_count"]]
            self.assertCountEqual(plotted_ids, expected)
        if report["processes"]:
            self.assert_rectangle_inside(report["processes"], terminal)
            occupied.append(report["processes"])
        if report["processes_hidden"]:
            self.assertIsNone(report["processes"])
        self.assert_rectangle_inside(report["setup"]["bounds"], terminal)
        self.assertEqual(report["shortcuts"], {"x": 0, "y": rows - 1, "width": cols, "height": 1})
        occupied.append(report["shortcuts"])
        # Header fields and plot interiors intentionally share their parent's
        # area. Only independent panels must never overlap.
        for i, first in enumerate(occupied):
            for second in occupied[i + 1:]:
                self.assertTrue(
                    first["x"] + first["width"] <= second["x"]
                    or second["x"] + second["width"] <= first["x"]
                    or first["y"] + first["height"] <= second["y"]
                    or second["y"] + second["height"] <= first["y"],
                    f"Overlapping panels: {first}, {second}",
                )

    def test_dump_geometry_and_metrics(self):
        for counts, extra_rows, rows, cols, extra_arguments, grouped in (
            ([1], 0, 24, 100, [], True),
            ([1, 2, 3, 4], 2, 44, 240, [], True),
            ([0, 1, 2, 4], 1, 44, 180, [], "columns"),  # GPU 0 has no chart: a header-only band
            ([4, 4, 4, 4], 3, 60, 240, [], True),
            ([0, 0, 0, 0], 2, 44, 180, ["--no-processes"], False),
            ([1, 1, 1, 1], 0, 24, 100, [], False),  # Compact fallback with merged plots.
            ([1, 2, 3, 4], 2, 44, 180, ["--legacy-layout"], False),
            ([4] * 64, 3, 512, 240, [], True),  # Long reports must not truncate or block on a full PTY.
        ):
            with self.subTest(counts=counts, extra_rows=extra_rows, arguments=extra_arguments):
                session = PreviewSession(
                    ["--gpus", str(len(counts)), "--metrics", ",".join(map(str, counts)),
                     "--extra-rows", str(extra_rows), *extra_arguments], rows, cols
                )
                try:
                    session.wait_for(b"SIMULATED")
                    report = session.dump_report()
                    self.assert_report_geometry(report, rows, cols, grouped)
                    self.assertEqual([d["metric_count"] for d in report["devices"]], counts)
                    self.assertEqual(report["total_gpus"], len(counts))
                    self.assertEqual(report["extra_header_rows"], extra_rows)
                    self.assertEqual(report["layout"], "original" if "--legacy-layout" in extra_arguments else "grouped")
                    self.assertEqual(report["processes_hidden"], "--no-processes" in extra_arguments)
                    if "--no-processes" in extra_arguments:
                        self.assertIsNone(report["processes"])
                finally:
                    self.assertEqual(session.close(), 0)

    def test_sriov_cells_fill_their_rows(self):
        # The headers take only the rows their cells need, at the width the
        # layout stretches them to, also when it stacks several GPUs. With
        # several PFs, every header takes the rows of the one needing the most.
        for rows, cols, gpus, metrics, vfs in ((40, 120, 1, "2", "4"), (40, 95, 1, "2", "8"), (40, 120, 1, "2", "63"),
                                               (40, 180, 1, "2", "4"), (40, 190, 2, "4,1", "3"), (40, 260, 2, "2", "3"),
                                               (40, 260, 3, "2", "7"), (52, 200, 3, "2", "4,0,8"),
                                               (52, 120, 4, "1", "0,3,0,5")):
            with self.subTest(rows=rows, cols=cols, gpus=gpus, metrics=metrics, vfs=vfs):
                session = PreviewSession(["--gpus", str(gpus), "--metrics", metrics, "--sriov-vfs", vfs], rows, cols)
                try:
                    session.wait_for(b"SIMULATED")
                    report = session.dump_report()
                    self.assert_report_geometry(report, rows, cols)
                    counts = [int(count) for count in vfs.split(",")]
                    needed = 0
                    for device, count in zip(report["devices"], counts):
                        header = device["header"]
                        sriov = header["fields"].get("sriov")
                        if not count:
                            self.assertIsNone(sriov)
                            continue
                        self.assertIsNotNone(sriov)
                        per_row = header["sriov_cells_per_row"]
                        needed = max(needed, -(-(count + 1) // per_row))
                        self.assertEqual(sriov["width"], header["bounds"]["width"])
                        self.assertEqual(sriov["height"], report["sriov_header_rows"])
                        self.assertEqual(sriov["y"] + sriov["height"],
                                         header["bounds"]["y"] + header["bounds"]["height"])
                    self.assertEqual(report["sriov_header_rows"], needed)
                finally:
                    self.assertEqual(session.close(), 0)

    def test_dump_after_resize_switch_and_gpu_selection(self):
        session = PreviewSession(["--gpus", "4", "--metrics", "1,2,3,4", "--extra-rows", "2"])
        try:
            session.wait_for(b"SIMULATED")
            session.resize(40, 240)
            session.wait_for(b"SIMULATED")
            session.send(b"t")
            session.wait_for(b"layout: original")
            session.send(b"\x1bOQ")
            session.wait_for(b"General Options")
            session.send(b"jjjj")
            session.wait_for(b"Select Monitored GPUs")
            session.send(b"l\n\x1b")
            session.wait_for(b"3 GPUs")
            report = session.dump_report()
            self.assert_report_geometry(report, 40, 240)
            self.assertEqual(report["layout"], "original")
            self.assertEqual(report["monitored_gpus"], 3)
            self.assertEqual([d["metric_count"] for d in report["devices"]], [2, 3, 4, 1])
            self.assertEqual([d["pci"] for d in report["devices"]],
                             ["0000:02:00.0", "0000:03:00.0", "0000:04:00.0", "0000:01:00.0"])
        finally:
            self.assertEqual(session.close(), 0)

    def test_compact_headers_follow_plot_order(self):
        # Reproduce the user's diagnostic, including a return to the compact
        # layout after resizing and switching between layouts. With one metric,
        # the four charts in one row keep the most history columns per line
        # asked for; two metrics would prefer two bands of wider charts.
        for mode in ("grouped", "original", "resized"):
            with self.subTest(mode=mode):
                arguments = ["--gpus", "4", "--metrics", "1"]
                if mode == "original":
                    arguments.append("--legacy-layout")
                session = PreviewSession(arguments, 52 if mode == "resized" else 30,
                                         180 if mode == "resized" else 136)
                try:
                    session.wait_for(b"SIMULATED")
                    if mode == "resized":
                        session.send(b"t")
                        session.wait_for(b"layout: original")
                        session.resize(30, 136)
                        session.wait_for(b"SIMULATED")
                        session.send(b"t")
                        session.wait_for(b"layout: grouped")
                    report = session.dump_report()
                    self.assert_report_geometry(report, 30, 136)
                    self.assertEqual([p["device_ids"] for p in report["plots"]], [[0], [1], [2], [3]])
                    self.assertEqual([p["bounds"] for p in report["plots"]],
                                     [{"x": x, "y": 7, "width": 34, "height": 14} for x in (0, 34, 68, 102)])
                    expected = ([(0, 0), (68, 0), (0, 4), (68, 4)] if mode == "original"
                                else [(0, 0), (0, 4), (68, 0), (68, 4)])
                    for device, (x, y) in zip(report["devices"], expected):
                        self.assertEqual(device["header"]["bounds"],
                                         {"x": x, "y": y, "width": 68, "height": 3})
                    self.assertEqual(report["processes"], {"x": 0, "y": 21, "width": 136, "height": 8})
                finally:
                    self.assertEqual(session.close(), 0)

    def test_dump_while_setup_is_open(self):
        session = PreviewSession(["--gpus", "4", "--extra-rows", "2"])
        try:
            session.wait_for(b"SIMULATED")
            session.send(b"\x1bOQ")
            session.wait_for(b"General Options")
            report = session.dump_report()
            self.assertTrue(report["setup"]["visible"])
            self.assert_report_geometry(report, 52, 180, grouped=True)
        finally:
            self.assertEqual(session.close(), 0)

    def test_dump_separates_pending_setup_edits(self):
        # Setup edits apply when it closes: a report taken while it is open
        # describes the layout on screen, and lists the edits apart.
        for keys, pending in ((b"ljjjjj\n", {"plots_hidden": True}),
                              (b"ljjj\n", {"layout": "original"})):
            with self.subTest(pending=pending):
                session = PreviewSession(["--gpus", "4", "--metrics", "2"])
                try:
                    session.wait_for(b"SIMULATED")
                    session.send(b"\x1bOQ")
                    session.wait_for(b"General Options")
                    session.send(keys)
                    session.wait_for(b"[*]")
                    report = session.dump_report()
                    self.assertTrue(report["setup"]["visible"])
                    self.assertEqual(report["pending"], pending)
                    self.assertFalse(report["plots_hidden"])
                    self.assertEqual(report["layout"], "grouped")
                    self.assertEqual(len(report["plots"]), 4)
                    self.assert_report_geometry(report, 52, 180, grouped=True)
                finally:
                    self.assertEqual(session.close(), 0)
        session = PreviewSession(["--gpus", "4", "--metrics", "2"])
        try:
            session.wait_for(b"SIMULATED")
            self.assertEqual(session.dump_report()["pending"], {})
        finally:
            self.assertEqual(session.close(), 0)

    def test_compact_plot_rows_have_their_own_headers(self):
        for extra_rows, mode in ((0, "grouped"), (1, "grouped"), (2, "grouped"), (3, "grouped"),
                                 (0, "original"), (0, "setup"), (0, "resized")):
            with self.subTest(extra_rows=extra_rows, mode=mode):
                rows = 52 + 4 * extra_rows
                arguments = ["--gpus", "4", "--metrics", "2", "--extra-rows", str(extra_rows)]
                if mode == "original":
                    arguments.append("--legacy-layout")
                session = PreviewSession(arguments, rows, 180 if mode == "resized" else 83)
                try:
                    session.wait_for(b"SIMULATED")
                    if mode == "resized":
                        session.resize(rows, 83)
                        session.wait_for(b"SIMULATED")
                    if mode == "setup":
                        session.send(b"\x1bOQ")
                        session.wait_for(b"General Options")
                    report = session.dump_report()
                    self.assert_report_geometry(report, rows, 83)
                    headers = [device["header"]["bounds"] for device in report["devices"]]
                    plots = [plot["bounds"] for plot in report["plots"]]
                    self.assertEqual([plot["device_ids"] for plot in report["plots"]], [[0], [1], [2], [3]])
                    if mode == "original":
                        self.assertLessEqual(headers[-1]["y"] + headers[-1]["height"], plots[0]["y"])
                        continue
                    self.assertEqual(plots[0]["y"], headers[1]["y"] + headers[1]["height"])
                    self.assertEqual(plots[1]["y"], plots[0]["y"])
                    self.assertEqual(headers[2]["y"], plots[0]["y"] + plots[0]["height"] + 1)
                    self.assertEqual(headers[3]["y"], headers[2]["y"] + headers[2]["height"] + 1)
                    self.assertEqual(plots[2]["y"], headers[3]["y"] + headers[3]["height"])
                    self.assertEqual(plots[3]["y"], plots[2]["y"])
                    self.assertEqual(report["setup"]["bounds"]["y"], plots[0]["y"])
                    self.assertEqual(report["setup"]["visible"], mode == "setup")
                    if extra_rows == 0:
                        self.assertEqual([header["y"] for header in headers], [0, 4, 19, 23])
                        self.assertEqual([plot["y"] for plot in plots], [7, 7, 26, 26])
                        self.assertEqual(report["processes"], {"x": 0, "y": 37, "width": 83, "height": 14})
                finally:
                    self.assertEqual(session.close(), 0)

    def test_fused_plots_have_distinct_fractional_time_labels(self):
        session = PreviewSession(["--gpus", "4", "--metrics", "2"], 35, 90)
        try:
            session.wait_for(b"SIMULATED")
            self.assertIn(b"1.5s", session.output)
            self.assertIn(b"0.5s", session.output)
            report = session.dump_report()
            self.assert_report_geometry(report, 35, 90)
            self.assertEqual([plot["device_ids"] for plot in report["plots"]], [[0, 1], [2, 3]])
            self.assertEqual([plot["inner"]["width"] for plot in report["plots"]], [40, 40])
        finally:
            self.assertEqual(session.close(), 0)

    def test_panel_visibility_combinations_and_resize(self):
        for legacy in (False, True):
            for mask in range(8):
                with self.subTest(legacy=legacy, mask=mask):
                    arguments = ["--gpus", "4", "--metrics", "1,2,3,4", "--extra-rows", "2"]
                    if legacy:
                        arguments.append("--legacy-layout")
                    for bit, option in ((1, "--no-headers"), (2, "--no-plot"), (4, "--no-processes")):
                        if mask & bit:
                            arguments.append(option)
                    session = PreviewSession(arguments, 52, 180)
                    try:
                        session.wait_for(b"SIMULATED")
                        if mask & 1:
                            self.assertNotIn(b"Device 0", session.output)
                            if not mask & 2:
                                self.assertIn(b"0: Demo GPU 0", session.output)
                            else:
                                self.assertNotIn(b"Demo GPU", session.output)
                        for rows, cols in ((35, 90), (52, 180)):
                            session.resize(rows, cols)
                            session.wait_for(b"SIMULATED")
                        report = session.dump_report()
                        self.assert_report_geometry(report, 52, 180)
                        self.assertEqual(report["headers_hidden"], bool(mask & 1))
                        self.assertEqual(report["plots_hidden"], bool(mask & 2))
                        self.assertEqual(report["processes_hidden"], bool(mask & 4))
                        self.assertEqual([d["metric_count"] for d in report["devices"]], [1, 2, 3, 4])
                        if mask & 1:
                            self.assertEqual(report["extra_header_rows"], 0)
                            if report["plots"]:
                                self.assertEqual(report["plots"][0]["bounds"]["y"], 0)
                            elif report["processes"]:
                                self.assertLessEqual(report["processes"]["y"], 1)
                        if mask == 7:
                            self.assertEqual(report["setup"]["bounds"]["y"], 0)
                    finally:
                        self.assertEqual(session.close(), 0)

    def test_existing_cli_short_options(self):
        session = PreviewSession(["-pP"])
        try:
            session.wait_for(b"SIMULATED")
            report = session.dump_report()
            self.assertTrue(report["plots_hidden"])
            self.assertTrue(report["processes_hidden"])
            self.assert_report_geometry(report, 52, 180)
        finally:
            self.assertEqual(session.close(), 0)

    def test_setup_can_hide_and_restore_panels(self):
        # Repeatedly free and recreate header windows and preserve plot metrics.
        for panel in ("headers", "plots", "processes"):
            for initially_hidden in (False, True):
                with self.subTest(panel=panel, initially_hidden=initially_hidden):
                    arguments = ["--gpus", "4", "--metrics", "1,2,3,4", "--extra-rows", "2"]
                    if initially_hidden:
                        arguments.append({"headers": "--no-headers", "plots": "--no-plot",
                                          "processes": "--no-processes"}[panel])
                    session = PreviewSession(arguments)
                    try:
                        session.wait_for(b"SIMULATED")
                        for _ in range(3):
                            session.send(b"\x1bOQ")
                            session.wait_for(b"Hide device headers")
                            if panel == "processes":
                                session.send(b"jjjl\n\x1b")
                            else:
                                index = 4 if panel == "headers" else 5
                                session.send(b"l" + b"j" * index + b"\n\x1b")
                            session.wait_for(b"SIMULATED")
                            session.resize(40, 240)
                            session.wait_for(b"SIMULATED")
                        report = session.dump_report()
                        self.assert_report_geometry(report, 40, 240)
                        for name in ("headers", "plots", "processes"):
                            self.assertEqual(report[name + "_hidden"], name == panel and not initially_hidden)
                        if not report["plots_hidden"]:
                            self.assertTrue(report["plots"])
                        self.assertEqual([d["metric_count"] for d in report["devices"]], [1, 2, 3, 4])
                    finally:
                        self.assertEqual(session.close(), 0)

    def test_setup_can_restore_all_hidden_panels(self):
        session = PreviewSession(["--no-headers", "-pP"])
        try:
            session.wait_for(b"SIMULATED")
            session.send(b"\x1bOQ")
            session.wait_for(b"Hide device headers")
            # General: enable headers and plots. Processes: enable the list.
            session.send(b"ljjjj\nj\nhjjjl\n\x1b")
            session.wait_for(b"SIMULATED")
            report = session.dump_report()
            self.assert_report_geometry(report, 52, 180)
            for panel in ("headers", "plots", "processes"):
                self.assertFalse(report[panel + "_hidden"])
            self.assertTrue(report["plots"])
        finally:
            self.assertEqual(session.close(), 0)

    def test_legend_values_after_resize(self):
        for hidden_headers in (False, True):
            with self.subTest(hidden_headers=hidden_headers):
                arguments = ["--gpus", "4", "--metrics", "2", "--no-processes"]
                if hidden_headers:
                    arguments.append("--no-headers")
                session = PreviewSession(arguments)
                try:
                    session.wait_for(b"SIMULATED")
                    session.send(b"\x1bOQ")
                    session.wait_for(b"General Options")
                    # Chart: enable legend values.
                    session.send(b"jjljj\n\x1b")
                    session.wait_for(b"SIMULATED")
                    self.assertIn(b"GiB", session.output)
                    if hidden_headers:
                        self.assertIn(b"0: Demo GPU 0", session.output)
                    rows, cols = (8, 100) if hidden_headers else (30, 136)
                    session.resize(rows, cols)
                    session.wait_for(b"SIMULATED")
                    report = session.dump_report()
                    self.assert_report_geometry(report, rows, cols)
                    self.assertNotIn("compact_plots", report)
                    self.assertTrue(report["legend_values"])
                    self.assertEqual(len(report["plots"]), 4)
                    if hidden_headers:
                        self.assertEqual([p["inner"]["height"] for p in report["plots"]], [5] * 4)
                        self.assertEqual([p["inner"]["width"] for p in report["plots"]], [20] * 4)
                finally:
                    self.assertEqual(session.close(), 0)

    def test_metric_changes_while_plots_are_hidden(self):
        session = PreviewSession(["--gpus", "4", "--metrics", "2", "--no-plot"])
        try:
            session.wait_for(b"SIMULATED")
            session.send(b"\x1bOQ")
            session.wait_for(b"General Options")
            # Disable GPU 0 utilization in Chart, then show plots in General.
            session.send(b"jjl" + b"j" * 8 + b"l\n\x1b")
            session.wait_for(b"SIMULATED")
            session.send(b"\x1bOQ")
            session.wait_for(b"Hide plots")
            session.send(b"ljjjjj\n\x1b")
            session.wait_for(b"SIMULATED")
            report = session.dump_report()
            self.assert_report_geometry(report, 52, 180)
            self.assertFalse(report["plots_hidden"])
            self.assertEqual([d["metric_count"] for d in report["devices"]], [1, 2, 2, 2])
            self.assertTrue(report["plots"])
        finally:
            self.assertEqual(session.close(), 0)

    def test_dump_after_metric_change(self):
        session = PreviewSession(["--gpus", "4", "--metrics", "2"])
        try:
            session.wait_for(b"SIMULATED")
            session.send(b"\x1bOQ")
            session.wait_for(b"General Options")
            # Select Chart, then GPU 0, and turn off its GPU utilization metric.
            session.send(b"jjl" + b"j" * 8 + b"l\n\x1b")
            session.wait_for(b"SIMULATED")
            report = session.dump_report()
            self.assert_report_geometry(report, 52, 180, grouped=True)
            self.assertEqual([d["metrics_mask"] for d in report["devices"]], [2, 3, 3, 3])
            self.assertEqual([d["metric_count"] for d in report["devices"]], [1, 2, 2, 2])
        finally:
            self.assertEqual(session.close(), 0)

    def test_regular_quit_does_not_dump(self):
        for key in (b"q", b"\x1b", b"\x1b[21~"):  # q, Escape, F10.
            with self.subTest(key=key):
                session = PreviewSession([])
                try:
                    session.wait_for(b"SIMULATED")
                    session.send(key)
                    session.finish()
                    self.assertIn(b"\x1b[?1049l", session.output)
                    self.assertNotIn(b"NVTOP_LAYOUT_REPORT", session.output)
                finally:
                    self.assertEqual(session.close(), 0)


if __name__ == "__main__":
    unittest.main()
