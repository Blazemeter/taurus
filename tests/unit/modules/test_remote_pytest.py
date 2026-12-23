import importlib.util
import json
import os
import tempfile

import yaml
from types import SimpleNamespace
from unittest import mock

from bzt.modules._remote_pytest import RemotePyTestExecutor, RemotePyTestLoadReader
from bzt.modules.functional import LoadSamplesReader
from bzt.utils import BetterDict, RESOURCES_DIR, load_class
from tests.unit import BZTestCase
from tests.unit.mocks import EngineEmul


def load_runner():
    spec = importlib.util.spec_from_file_location("pytest_runner_under_test",
                                                  os.path.join(RESOURCES_DIR, "pytest_runner.py"))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def report(test, when, duration=0.1, start=None, stop=None):
    return SimpleNamespace(nodeid="t.py::" + test, location=("t.py", 1, test), when=when, duration=duration,
                           passed=True, failed=False, skipped=False, start=start, stop=stop)


class FakeMonitor(object):
    def __init__(self, counter):
        self.counter = counter
        self.windows = []

    def bytes_between(self, start, end):
        self.windows.append((start, end))
        return self.counter(start, end)


class TestRemoteRecordingPlugin(BZTestCase):
    def setUp(self):
        super(TestRemoteRecordingPlugin, self).setUp()
        self.runner = load_runner()
        self.report_path = tempfile.mktemp(suffix=".ldjson")

    def tearDown(self):
        if os.path.exists(self.report_path):
            os.remove(self.report_path)
        super(TestRemoteRecordingPlugin, self).tearDown()

    def _rows(self):
        with open(self.report_path) as fds:
            return [json.loads(line) for line in fds if line.strip()]

    def _feed(self, plugin, reports):
        plugin.prepare()
        for rep in reports:
            plugin.pytest_runtest_logreport(rep)
        plugin.post_process()

    def test_interleaved_workers(self):
        """Reports of two tests running in parallel (pytest-xdist) must not be mixed up"""
        plugin = self.runner.RemoteRecordingPlugin(self.report_path)
        self._feed(plugin, [
            report("test_a", "setup"), report("test_b", "setup"),
            report("test_a", "call"), report("test_b", "call"),
            report("test_a", "teardown"), report("test_b", "teardown"),
        ])
        rows = self._rows()
        self.assertEqual(["test_a", "test_b"], sorted(row["test_case"] for row in rows))
        self.assertEqual([2, 2], [row["concurrency"] for row in rows])
        self.assertEqual({"PASSED"}, {row["status"] for row in rows})

    def test_sequential_tests(self):
        plugin = self.runner.RemoteRecordingPlugin(self.report_path)
        self._feed(plugin, [
            report("test_a", "setup"), report("test_a", "call"), report("test_a", "teardown"),
            report("test_b", "setup"), report("test_b", "call"), report("test_b", "teardown"),
        ])
        rows = self._rows()
        self.assertEqual(["test_a", "test_b"], [row["test_case"] for row in rows])
        self.assertEqual([1, 1], [row["concurrency"] for row in rows])

    def test_state_is_cleaned_after_teardown(self):
        plugin = self.runner.RemoteRecordingPlugin(self.report_path)
        self._feed(plugin, [report("test_a", "setup"), report("test_a", "call"), report("test_a", "teardown")])
        self.assertEqual({}, plugin._samples)
        self.assertEqual({}, plugin._peaks)

    def test_default_plugin_output_is_unchanged(self):
        """Without --remote-metrics the rows have no extra keys"""
        plugin = self.runner.RecordingPlugin(self.report_path)
        self._feed(plugin, [report("test_a", "setup"), report("test_a", "call"), report("test_a", "teardown")])
        rows = self._rows()
        self.assertEqual(1, len(rows))
        self.assertNotIn("concurrency", rows[0])
        self.assertNotIn("workerID", rows[0])

    def _monitored(self, counter, reports):
        monitor = FakeMonitor(counter)
        plugin = self.runner.RemoteRecordingPlugin(self.report_path, monitor)
        self._feed(plugin, reports)
        return monitor, self._rows()

    def test_bytes_of_test(self):
        monitor, rows = self._monitored(lambda start, end: 1000, [
            report("test_a", "setup", start=100.0), report("test_a", "call"),
            report("test_a", "teardown", stop=110.0),
        ])
        self.assertEqual([1000], [row["bytes"] for row in rows])
        self.assertEqual([(100.0, 110.0)], monitor.windows)  # the worker's timestamps, not the time of arrival

    def test_bytes_are_shared_between_parallel_tests(self):
        monitor, rows = self._monitored(lambda start, end: 1000, [
            report("test_a", "setup", start=100.0), report("test_b", "setup", start=100.0),
            report("test_a", "call"), report("test_b", "call"),
            report("test_a", "teardown", stop=110.0), report("test_b", "teardown", stop=110.0),
        ])
        self.assertEqual([500, 500], [row["bytes"] for row in rows])

    def test_bytes_are_not_mixed_between_sequential_tests(self):
        monitor, rows = self._monitored(lambda start, end: int(end - start) * 10, [
            report("test_a", "setup", start=100.0), report("test_a", "call"),
            report("test_a", "teardown", stop=102.0),
            report("test_b", "setup", start=102.0), report("test_b", "call"),
            report("test_b", "teardown", stop=107.0),
        ])
        self.assertEqual([20, 50], [row["bytes"] for row in rows])

    def test_bytes_are_split_between_rows_of_one_test(self):
        samples = [SimpleNamespace(status="PASSED", duration=3.0), SimpleNamespace(status="PASSED", duration=1.0),
                   SimpleNamespace(status="SKIPPED", duration=5.0)]
        plugin = self.runner.RemoteRecordingPlugin(self.report_path, FakeMonitor(lambda start, end: 0))
        plugin._test_bytes = 1000
        plugin._before_rows(samples)
        self.assertEqual([750, 250], [plugin._row_bytes[id(sample)] for sample in samples[:2]])
        self.assertNotIn(id(samples[2]), plugin._row_bytes)

    def test_no_bytes_when_monitor_is_disabled(self):
        monitor, rows = self._monitored(lambda start, end: None, [
            report("test_a", "setup", start=100.0), report("test_a", "call"), report("test_a", "teardown", stop=110.0),
        ])
        self.assertNotIn("bytes", rows[0])

    def test_no_bytes_without_monitor(self):
        plugin = self.runner.RemoteRecordingPlugin(self.report_path)
        self._feed(plugin, [report("test_a", "setup"), report("test_a", "call"), report("test_a", "teardown")])
        self.assertNotIn("bytes", self._rows()[0])

    def test_bytes_are_not_carried_to_next_test(self):
        results = iter([1000, None])
        monitor, rows = self._monitored(lambda start, end: next(results), [
            report("test_a", "setup", start=100.0), report("test_a", "call"), report("test_a", "teardown", stop=101.0),
            report("test_b", "setup", start=101.0), report("test_b", "call"), report("test_b", "teardown", stop=102.0),
        ])
        self.assertEqual([1000, None], [row.get("bytes") for row in rows])

    def _plugin_used(self, **kwargs):
        used = []

        def fake_main(args, plugins):
            plugins[0].test_count = 1
            used.append(plugins[0])
            return 0

        with mock.patch.object(self.runner.pytest, "main", side_effect=fake_main):
            self.runner.run_pytest(["t.py"], self.report_path, 1, 0, "0", **kwargs)
        return used[0]

    def test_plugin_choice(self):
        self.assertIsInstance(self._plugin_used(remote_metrics=True), self.runner.RemoteRecordingPlugin)
        self.assertNotIsInstance(self._plugin_used(), self.runner.RemoteRecordingPlugin)


class TestRemotePyTestLoadReader(BZTestCase):
    ROW = {"test_case": "test_a", "test_suite": "s", "status": "PASSED", "start_time": 1000.5, "duration": 1.5}

    def _reader(self):
        return RemotePyTestLoadReader(tempfile.mktemp(), mock.MagicMock())

    def test_concurrency_from_row(self):
        sample = self._reader().extract_sample(dict(self.ROW, concurrency=3))
        self.assertEqual(3, sample[2])
        self.assertEqual("test_a", sample[1])
        self.assertEqual(1.5, sample[3])

    def test_no_concurrency_in_row(self):
        sample = self._reader().extract_sample(dict(self.ROW))
        self.assertEqual(1, sample[2])

    def test_skipped_is_ignored(self):
        self.assertIsNone(self._reader().extract_sample(dict(self.ROW, status="SKIPPED", concurrency=3)))

    def test_bytes_from_row(self):
        self.assertEqual(2048, self._reader().extract_sample(dict(self.ROW, bytes=2048))[9])
        self.assertEqual(0, self._reader().extract_sample(dict(self.ROW, bytes=0))[9])

    def test_no_bytes_in_row(self):
        self.assertIsNone(self._reader().extract_sample(dict(self.ROW))[9])

    def test_default_reader_ignores_concurrency(self):
        reader = LoadSamplesReader(tempfile.mktemp(), mock.MagicMock())
        self.assertEqual(1, reader.extract_sample(dict(self.ROW, concurrency=3))[2])


class TestRemotePyTestExecutor(BZTestCase):
    def test_load_reader_class(self):
        obj = RemotePyTestExecutor()
        obj.log = mock.MagicMock()
        self.assertIsInstance(obj.create_load_reader("report.ldjson"), RemotePyTestLoadReader)

    def test_runner_gets_remote_metrics_flag(self):
        obj = RemotePyTestExecutor()
        obj.engine = EngineEmul()
        obj.settings = BetterDict()
        obj.execution = BetterDict.from_dict({"scenario": {"script": "t.py"}})
        obj.script = "t.py"
        obj.remote_artifacts_path = "C:/art"
        obj.remote_report_path = "C:/art/report.ldjson"
        obj.report_file = "report.ldjson"
        obj.file_url = "http://bridge/file"
        with mock.patch.object(obj, "upload_file"), \
                mock.patch.object(obj, "command", return_value={"pid": 1}) as command, \
                mock.patch("bzt.modules._remote_pytest.BridgeFilePuller"):
            obj.startup()
        self.assertIn("--remote-metrics", command.call_args[0][0])

    def _startup_cmdline(self, settings):
        obj = RemotePyTestExecutor()
        obj.engine = EngineEmul()
        obj.settings = BetterDict.from_dict(settings)
        obj.execution = BetterDict.from_dict({"scenario": {"script": "t.py"}})
        obj.script = "t.py"
        obj.remote_artifacts_path = "C:/art"
        obj.remote_report_path = "C:/art/report.ldjson"
        obj.report_file = "report.ldjson"
        obj.file_url = "http://bridge/file"
        with mock.patch.object(obj, "upload_file"), \
                mock.patch.object(obj, "command", return_value={"pid": 1}) as command, \
                mock.patch("bzt.modules._remote_pytest.BridgeFilePuller"):
            obj.startup()
        return command.call_args[0][0]

    def test_runner_gets_default_network_processes(self):
        cmdline = self._startup_cmdline({})
        self.assertIn("--net-processes saplogon.exe,sapgui.exe", cmdline)

    def test_network_processes_setting(self):
        cmdline = self._startup_cmdline({"network-processes": ["app.exe"]})
        self.assertIn("--net-processes app.exe", cmdline)

    def test_network_monitoring_can_be_disabled(self):
        self.assertNotIn("--net-processes", self._startup_cmdline({"network-processes": []}))


class TestRemoteModuleRegistry(BZTestCase):
    REMOTE = {
        "remote-pytest": "bzt.modules._remote_pytest.RemotePyTestExecutor",
        "remote-jmeter": "bzt.modules.jmeter.RemoteJmeterExecutor",
        "remote-junit": "bzt.modules.java.RemoteJUnitTester",
        "remote-selenium": "bzt.modules._selenium.RemoteSeleniumExecutor",
        "remote-playwright": "bzt.modules._remote_playwright.RemotePlaywrightExecutor",
    }
    NORMAL = {
        "pytest": "bzt.modules._pytest.PyTestExecutor",
        "jmeter": "bzt.modules.jmeter.JMeterExecutor",
        "junit": "bzt.modules.java.JUnitTester",
        "selenium": "bzt.modules._selenium.SeleniumExecutor",
        "playwright": "bzt.modules.javascript.PlaywrightTester",
    }

    def setUp(self):
        super(TestRemoteModuleRegistry, self).setUp()
        with open(os.path.join(RESOURCES_DIR, "10-base-config.yml")) as fds:
            documents = [doc for doc in yaml.safe_load_all(fds) if doc]
        self.modules = next(doc["modules"] for doc in documents if "modules" in doc)

    def test_remote_aliases_are_registered(self):
        for alias, class_name in self.REMOTE.items():
            self.assertEqual(class_name, self.modules[alias]["class"], alias)
            load_class(class_name)

    def test_normal_aliases_are_unchanged(self):
        for alias, class_name in self.NORMAL.items():
            self.assertEqual(class_name, self.modules[alias]["class"], alias)

    def test_remote_jmeter_has_protocol_handlers(self):
        self.assertTrue(self.modules["jmeter"]["protocol-handlers"])
        self.assertEqual(self.modules["jmeter"]["protocol-handlers"],
                         self.modules["remote-jmeter"]["protocol-handlers"])


class TestNetworkMonitor(BZTestCase):
    def setUp(self):
        super(TestNetworkMonitor, self).setUp()
        self.runner = load_runner()

    def _monitor(self, names=("sap.exe",)):
        monitor = self.runner.NetworkMonitor(names)
        monitor._pids = frozenset([10])
        monitor.enabled = True
        monitor._times = [100.0, 110.0]
        monitor._totals = [0, 1000]
        return monitor

    def test_only_given_processes_are_counted(self):
        monitor = self._monitor()
        monitor._on_event((10, {"PID": 10, "size": 100}))   # TCP send of the watched process
        monitor._on_event((11, {"PID": 10, "size": 50}))    # TCP receive of the watched process
        monitor._on_event((10, {"PID": 99, "size": 700}))   # another process
        monitor._on_event((12, {"PID": 10, "size": 700}))   # not a data event
        monitor._on_event((10, {"PID": 10}))                # no size
        monitor._on_event(None)
        self.assertEqual(150, monitor._total)

    def test_interpolation(self):
        monitor = self._monitor()
        self.assertEqual(0.0, monitor._cumulative(90.0))
        self.assertEqual(500.0, monitor._cumulative(105.0))
        self.assertEqual(1000.0, monitor._cumulative(120.0))

    def test_bytes_between(self):
        monitor = self._monitor()
        monitor._total = 1000
        monitor._times, monitor._totals = [100.0, 110.0], [0, 1000]
        with mock.patch.object(monitor, "_snapshot"):
            self.assertEqual(500, monitor.bytes_between(102.0, 107.0))
            self.assertEqual(0, monitor.bytes_between(107.0, 102.0))

    def test_disabled_monitor_reports_nothing(self):
        monitor = self.runner.NetworkMonitor(["sap.exe"])
        self.assertIsNone(monitor.bytes_between(1, 2))

    def test_start_without_etw_package_does_not_fail(self):
        monitor = self.runner.NetworkMonitor(["sap.exe"])
        with mock.patch.dict("sys.modules", {"etw": None}):
            monitor.start()
        self.assertFalse(monitor.enabled)
        self.assertIsNone(monitor.bytes_between(1, 2))
        monitor.stop()

    def test_nothing_to_watch(self):
        monitor = self.runner.NetworkMonitor([" ", ""])
        monitor.start()
        self.assertFalse(monitor.enabled)
