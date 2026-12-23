"""
Copyright 2017 BlazeMeter Inc.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

   http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
"""
import bisect
import json
import os.path
import sys
import threading
import time
from optparse import OptionParser, BadOptionError, AmbiguousOptionError

import pytest

import apiritif
from apiritif.samples import Sample, ApiritifSampleExtractor


class NetworkMonitor(object):
    """
    Counts network bytes (sent + received) of the given processes on the host using ETW
    (Microsoft-Windows-Kernel-Network), so the traffic of everything else (RDP, bridge, other agents) is excluded.
    Needs the `etw` (pywintrace) package, `psutil` and admin rights. If any of them is missing the monitor stays
    disabled and bytes_between() returns None, so no "bytes" are reported.
    """
    PROVIDER_NAME = "Microsoft-Windows-Kernel-Network"
    PROVIDER_GUID = "{7DD42A49-5329-4832-8DFD-43D979153A88}"
    TRAFFIC_EVENTS = {10, 11, 26, 27, 42, 43, 58, 59}  # TCP/UDP send+recv, IPv4+IPv6
    PID_REFRESH = 2.0

    def __init__(self, process_names, interval=0.5):
        self._names = set(name.strip().lower() for name in process_names if name.strip())
        self._interval = interval
        self._lock = threading.Lock()
        self._pids = frozenset()
        self._total = 0
        self._times = [time.time()]
        self._totals = [0]
        self._job = None
        self._stop = threading.Event()
        self.enabled = False

    def start(self):
        if not self._names:
            return
        try:
            import etw
            provider = etw.ProviderInfo(self.PROVIDER_NAME, etw.GUID(self.PROVIDER_GUID))
            self._job = etw.ETW(providers=[provider], event_callback=self._on_event)
            self._refresh_pids()
            self._job.start()
        except BaseException as exc:  # package missing, not admin, not Windows...
            print("Warning: network monitoring disabled: %s" % exc)
            return

        self.enabled = True
        sampler = threading.Thread(target=self._sample_loop, name="net-monitor")
        sampler.daemon = True
        sampler.start()

    def stop(self):
        self._stop.set()
        if self._job is not None:
            try:
                self._job.stop()
            except BaseException as exc:
                print("Warning: couldn't stop network monitoring: %s" % exc)

    def _refresh_pids(self):
        import psutil
        self._pids = frozenset(proc.info['pid'] for proc in psutil.process_iter(['pid', 'name'])
                               if (proc.info.get('name') or '').lower() in self._names)

    def _on_event(self, item):
        try:
            event_id, event = item
            if event_id not in self.TRAFFIC_EVENTS or int(event.get("PID", -1)) not in self._pids:
                return
            size = int(event.get("size", 0))
        except (TypeError, ValueError, AttributeError):
            return

        with self._lock:
            self._total += size

    def _snapshot(self):
        with self._lock:
            self._times.append(time.time())
            self._totals.append(self._total)

    def _sample_loop(self):
        last_refresh = 0
        while not self._stop.wait(self._interval):
            if time.time() - last_refresh >= self.PID_REFRESH:
                last_refresh = time.time()
                try:
                    self._refresh_pids()
                except BaseException:
                    pass
            self._snapshot()

    def _cumulative(self, timestamp):
        """Linear interpolation of the byte counter between two snapshots"""
        idx = bisect.bisect_right(self._times, timestamp)
        if idx == 0:
            return 0.0
        if idx >= len(self._times):
            return float(self._totals[-1])
        t0, t1 = self._times[idx - 1], self._times[idx]
        c0, c1 = self._totals[idx - 1], self._totals[idx]
        return c0 + (c1 - c0) * ((timestamp - t0) / (t1 - t0) if t1 > t0 else 0)

    def bytes_between(self, start, end):
        if not self.enabled:
            return None
        self._snapshot()
        with self._lock:
            return int(max(0.0, self._cumulative(end) - self._cumulative(start)))


class RecordingPlugin(object):
    def __init__(self, report_path):
        self._report_path = report_path
        self._report_fds = None
        self.test_count = 0
        self.failed_tests = 0
        self.passed_tests = 0
        self._sample = None
        self.start_time = None
        self.end_time = None
        self.apiritif_extractor = ApiritifSampleExtractor()

    def prepare(self):
        if self._report_fds is None:
            self._report_fds = open(self._report_path, 'w')

    def post_process(self):
        if self._report_fds is not None:
            self._report_fds.close()
            self._report_fds = None

    def _write_sample(self, sample):
        if self._report_fds is None:
            raise ValueError("Plugin wasn't prepared")

        self._report_fds.write("%s\n" % json.dumps(sample.to_dict()))
        self._report_fds.flush()

    def _write_stdout_report(self, label):
        report_pattern = "%s,Total:%d Passed:%d Failed:%d\n"
        sys.stdout.write(report_pattern % (label, self.test_count, self.passed_tests, self.failed_tests))
        sys.stdout.flush()

    def _fill_sample(self, report, status):

        # check following
        filename, lineno, test_case = report.location
        test_suite = os.path.splitext(os.path.basename(filename))[0]
        start_time = time.time() - report.duration

        if self._sample is None:
            self._sample = Sample(test_suite=test_suite, test_case=test_case, status=status,
                                  duration=report.duration, start_time=start_time)
            self._sample.extras = {"filename": filename}

        if status == 'FAILED':
            self._sample.error_msg = report.longrepr.reprcrash.message

    def _report_sample(self, label):
        if self._sample.status == "PASSED":
            self.passed_tests += 1
        elif self._sample.status in ["BROKEN", "FAILED"]:
            self.failed_tests += 1

        samples_processed = self._process_apiritif_samples(self._sample, label)
        if not samples_processed:
            self._before_rows([self._sample])
            self._process_sample(self._sample, label)

        self._sample = None

    def _before_rows(self, samples):
        """Called with all the samples of one test right before they are written"""

    def _process_sample(self, sample, label):
        self._write_sample(sample)
        self._write_stdout_report(label)

    def _process_apiritif_samples(self, sample, label):
        samples_processed = 0

        recording = apiritif.recorder.pop_events(from_ts=self.start_time, to_ts=self.end_time)
        if not recording:
            return samples_processed

        try:
            samples = self.apiritif_extractor.parse_recording(recording, sample)
        except BaseException as exc:
            print("Warning: Couldn't parse recording: %s" % exc)
            samples = []

        self._before_rows(samples)
        for sample in samples:
            samples_processed += 1
            self._process_sample(sample, label)

        return samples_processed

    def pytest_runtest_logreport(self, report):
        filename, lineno, test_name = report.location
        if report.when == 'call':
            if report.passed:
                self._fill_sample(report, "PASSED")
            elif report.failed:
                self._fill_sample(report, "FAILED")
            elif report.skipped:
                self._fill_sample(report, "SKIPPED")
        elif report.when == 'setup':
            self.test_count += 1
            self.start_time = time.time()
            if report.failed:
                self._fill_sample(report, "BROKEN")
            elif report.skipped:
                self._fill_sample(report, "SKIPPED")
        elif report.when == 'teardown':
            if not report.passed:
                if self._sample.status not in ["FAILED", "BROKEN"]:
                    self._fill_sample(report, "BROKEN")
                else:
                    self._sample.status = "BROKEN"
            self.end_time = time.time()
            self._report_sample(test_name)


class RemoteRecordingPlugin(RecordingPlugin):
    """
    Used only with --remote-metrics (RemotePyTestExecutor). Keeps the state of every test separately, because
    under pytest-xdist the reports of concurrently running tests interleave, and writes the number of tests
    running at the same time ("concurrency") into every row. When a network monitor is given, also writes the
    network bytes of the test ("bytes"). The monitor counts host-wide, so the bytes counted while several tests
    were running are shared between them equally, and the bytes of a test are spread over its rows by duration.
    """

    def __init__(self, report_path, monitor=None):
        super(RemoteRecordingPlugin, self).__init__(report_path)
        self._monitor = monitor
        self._samples = {}
        self._peaks = {}
        self._starts = {}
        self._current_node = None
        self._test_bytes = None
        self._row_bytes = {}

    def pytest_sessionstart(self, session):
        self._samples.clear()
        self._peaks.clear()
        self._starts.clear()

    def _write_sample(self, sample):
        if self._report_fds is None:
            raise ValueError("Plugin wasn't prepared")

        row = sample.to_dict()
        row["concurrency"] = self._peaks.get(self._current_node, 1)
        if self._row_bytes.get(id(sample)) is not None:
            row["bytes"] = self._row_bytes[id(sample)]
        self._report_fds.write("%s\n" % json.dumps(row))
        self._report_fds.flush()

    def _before_rows(self, samples):
        self._row_bytes = {}
        if self._test_bytes is None:
            return

        rows = [sample for sample in samples if sample.status != "SKIPPED"]  # skipped rows are ignored by Taurus
        total = sum(sample.duration or 0 for sample in rows)
        for sample in rows:
            share = (sample.duration or 0) / total if total > 0 else 1.0 / len(rows)
            self._row_bytes[id(sample)] = int(self._test_bytes * share)

    def _bytes_of_test(self, report):
        start = self._starts.get(report.nodeid)
        if self._monitor is None or start is None:
            return None

        end = getattr(report, "stop", None) or time.time()
        total = self._monitor.bytes_between(start, end)
        return None if total is None else int(total / self._peaks.get(report.nodeid, 1))

    def pytest_runtest_logreport(self, report):
        node = report.nodeid
        if report.when == 'setup':
            self._peaks[node] = 1
            # under pytest-xdist the report is received later than the test ran, so use the worker's timestamps
            self._starts[node] = getattr(report, "start", None) or time.time() - report.duration
            running = len(self._peaks)
            for other in self._peaks:
                self._peaks[other] = max(self._peaks[other], running)
        elif report.when == 'teardown':
            self._test_bytes = self._bytes_of_test(report)

        self._current_node = node
        self._sample = self._samples.pop(node, None)
        try:
            super(RemoteRecordingPlugin, self).pytest_runtest_logreport(report)
        finally:
            if self._sample is not None:
                self._samples[node] = self._sample
            self._sample = None
            if report.when == 'teardown':
                self._samples.pop(node, None)
                self._peaks.pop(node, None)
                self._starts.pop(node, None)
                self._test_bytes = None
                self._row_bytes = {}
            self._current_node = None


def run_pytest(argv, report_path, iteration_limit, duration_limit, numprocesses, remote_metrics=False,
               net_processes=()):
    monitor = None
    if remote_metrics and net_processes:
        monitor = NetworkMonitor(net_processes)
        monitor.start()
    plugin = RemoteRecordingPlugin(report_path, monitor) if remote_metrics else RecordingPlugin(report_path)
    plugin.prepare()
    start_time = int(time.time())
    iteration = 0
    try:
        while True:
            retcode = pytest.main(['-s'] + argv, plugins=[plugin])
            iteration += 1

            if retcode == 2:  # interrupted by user, aka --exitfirst
                break
            if 0 < duration_limit < int(time.time()) - start_time:
                break
            if iteration >= iteration_limit:
                break

    finally:
        if monitor is not None:
            monitor.stop()
        plugin.post_process()
        if plugin.test_count == 0:
            raise ValueError("Nothing to test. No tests were found.")


class SkippingUnknownOptionParser(OptionParser):
    """
    An unknown option pass-through implementation of OptionParser.
    """
    def _process_args(self, largs, rargs, values):
        while rargs:
            try:
                OptionParser._process_args(self, largs, rargs, values)
            except (BadOptionError, AmbiguousOptionError) as e:
                largs.append(e.opt_str)


if __name__ == '__main__':
    parser = SkippingUnknownOptionParser()
    parser.add_option('-r', '--report-file', action='store', default='report.ldjson')
    parser.add_option('-i', '--iterations', action='store', default=0)
    parser.add_option('-d', '--duration', action='store', default=0)
    parser.add_option('-n', '--numprocesses', action='store', default=0)
    parser.add_option('--remote-metrics', action='store_true', default=False)
    parser.add_option('--net-processes', action='store', default='')
    opts, args = parser.parse_args()

    opts.iterations = int(opts.iterations)
    opts.duration = float(opts.duration)
    if opts.numprocesses:
        args.extend(['-n', opts.numprocesses])
        args.extend(['--dist', 'loadscope'])

    if opts.iterations == 0:
        if opts.duration > 0:
            opts.iterations = sys.maxsize
        else:
            opts.iterations = 1

    run_pytest(args, opts.report_file, int(opts.iterations), float(opts.duration), str(opts.numprocesses),
               opts.remote_metrics, [name for name in opts.net_processes.split(',') if name.strip()])
