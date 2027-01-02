from os.path import join
from tempfile import TemporaryDirectory

import bzt

from bzt.modules.aggregator import DataPoint, KPISet
from bzt.modules.k6 import K6Executor, K6LogReader
from bzt.utils import EXE_SUFFIX
from tests.unit import BZTestCase, ExecutorTestCase, RESOURCES_DIR, ROOT_LOGGER

TOOL_NAME = join(RESOURCES_DIR, "k6", "k6_mock" + EXE_SUFFIX)
K6_SCRIPT = join(RESOURCES_DIR, "k6", "k6_script.js")


class TestK6Executor(ExecutorTestCase):
    EXECUTOR = K6Executor
    CMD_LINE = None

    def start_subprocess(self, args, **kwargs):
        self.CMD_LINE = " ".join(args)

    def test_full(self):
        self.configure({"execution": {
            "concurrency": 5,
            "hold-for": "30",
            "iterations": 50,
            "scenario": {"script": K6_SCRIPT}}})

        tmp_eac = bzt.utils.exec_and_communicate
        try:
            bzt.utils.exec_and_communicate = lambda *args, **kwargs: ("", "")
            self.obj.prepare()
        finally:
            bzt.utils.exec_and_communicate = tmp_eac

        self.obj.get_widget()
        self.obj.k6.tool_name = TOOL_NAME
        self.obj.startup()
        self.obj.check()
        self.obj.shutdown()
        self.obj.post_process()

    def simple_run(self, config):
        self.configure(config)

        tmp_eac = bzt.utils.exec_and_communicate
        try:
            bzt.utils.exec_and_communicate = lambda *args, **kwargs: ("", "")
            self.obj.prepare()
        finally:
            bzt.utils.exec_and_communicate = tmp_eac

        self.obj.engine.start_subprocess = self.start_subprocess
        self.obj.startup()
        self.obj.post_process()

    def test_kpi_file(self):
        self.simple_run({
            "execution": {
                "scenario": {"script": K6_SCRIPT},
                "executor": "k6"
            },
        })
        self.assertIn(f"--out csv={self.obj.kpi_file}", self.CMD_LINE)

    def test_concurrency(self):
        self.simple_run({
            "execution": {
                "concurrency": "5",
                "scenario": {"script": K6_SCRIPT},
                "executor": "k6"
            },
        })
        self.assertIn("--vus 5", self.CMD_LINE)

    def test_hold_for(self):
        self.simple_run({
            "execution": {
                "hold-for": "30",
                "scenario": {"script": K6_SCRIPT},
                "executor": "k6"
            },
        })
        self.assertIn("--duration 30s", self.CMD_LINE)

    def test_iterations(self):
        self.simple_run({
            "execution": {
                "iterations": "100",
                "scenario": {"script": K6_SCRIPT},
                "executor": "k6"
            },
        })
        self.assertIn("--iterations 100", self.CMD_LINE)

    def test_ramp_up(self):
        self.simple_run({
            "execution": {
                "ramp-up": "60s",
                "hold-for": "180s",
                "concurrency": "10",
                "scenario": {"script": K6_SCRIPT},
                "executor": "k6"
            },
        })
        self.assertIn("--stage 60s:10", self.CMD_LINE)
        self.assertIn("--stage 120s:10", self.CMD_LINE)
        self.assertNotIn("--iterations", self.CMD_LINE)
        self.assertNotIn("--duration", self.CMD_LINE)
        self.assertNotIn("--vu", self.CMD_LINE)

    def test_iterations_multiplied(self):
        self.simple_run({
            "execution": {
                "iterations": "10",
                "concurrency": "10",
                "scenario": {"script": K6_SCRIPT},
                "executor": "k6"
            },
        })
        self.assertIn("--iterations 100", self.CMD_LINE)


class TestK6Reader(BZTestCase):
    def test_read(self):
        log_path = join(RESOURCES_DIR, "k6", "k6_kpi.csv")
        obj = K6LogReader(log_path, ROOT_LOGGER)
        points = list(obj.datapoints(True))

        self.assertEqual(len(points), 4)

        for datapoint in points:
            self.assertTrue(datapoint['ts'] > 1500000000)
        self.assertEqual(points[-1][DataPoint.CUMULATIVE][''][KPISet.SUCCESSES], 2)
        self.assertEqual(points[-1][DataPoint.CUMULATIVE][''][KPISet.FAILURES], 2)

    def read_request_results(self, *rows):
        with TemporaryDirectory() as folder:
            log_path = join(folder, "k6.csv")
            with open(log_path, "w", encoding="utf-8", newline="") as log:
                log.write('metric_name,timestamp,metric_value,error,expected_response,name,status,extra_tags\n')
                log.writelines(rows)

            reader = K6LogReader(log_path, ROOT_LOGGER)
            try:
                return list(reader.datapoints(final_pass=True))[-1][DataPoint.CUMULATIVE]
            finally:
                reader.file.close()

    def test_read_quoted_request_fields(self):
        results = self.read_request_results(
            'http_reqs,1700000000,1,,true,"price, ""discounted""",200,\n',
            'http_reqs,1700000001,1,,false,"price, unavailable",503,\n',
        )

        success = results['price, "discounted"']
        self.assertEqual(success[KPISet.RESP_CODES], {"200": 1})
        self.assertEqual(success[KPISet.SUCCESSES], 1)

        failure = results["price, unavailable"]
        self.assertEqual(failure[KPISet.RESP_CODES], {"503": 1})
        self.assertEqual(failure[KPISet.FAILURES], 1)
        self.assertEqual(failure[KPISet.ERRORS][0]["msg"], "Response code: 503")

    def test_read_request_with_large_csv_field(self):
        long_name = "a" * 140000
        results = self.read_request_results(
            f"http_reqs,1700000000,1,,true,{long_name},200,\n",
        )

        self.assertEqual(results[long_name][KPISet.RESP_CODES], {"200": 1})
