"""A fake Jenkins + Docker Hub world for graph tests: no network, no sleeping.

Values mirror a real day (2026-12-03): master #14948 built and pushed unstable,
registry config 57bf..., scan #390 had seen the previous image 11e59a... .
"""
from __future__ import annotations

import json
import re
from datetime import datetime, timedelta, timezone
from pathlib import Path

FIXTURES = Path(__file__).with_name("fixtures")
J = "https://blazect-jenkins.blazemeter.com"
SCAN_JOB = f"{J}/job/prisma-cloud-ondemand-scan"
MASTER_JOB = f"{J}/job/taurus-community-master"

OLD_CONFIG = "sha256:11e59a1ce43938faba965f6f8837a965e8fb099fbe3aed919ea951ac61a35aea"
NEW_CONFIG = "sha256:57bf3cdabc1b3bbee34c75526bed119ae83bcc4d266785449f79793d112835bd"
NEW_MANIFEST = "sha256:0e482058b3c3e2dde86d6f0f7a4a96034031fe90f13a8c1367fde6dc96ffdaf1"
PUSHED_AT = "2026-12-03T12:58:39.236411Z"
CREATED = "2026-12-03T12:49:23.492301091Z"


def ms(iso: str) -> int:
    return int(datetime.fromisoformat(iso.replace("Z", "+00:00")).timestamp() * 1000)


def sample_csv(image_id: str = NEW_CONFIG) -> str:
    return (FIXTURES / "scan_390_sample.csv").read_text().replace(OLD_CONFIG, image_id)


def sample_json(image_id: str = NEW_CONFIG) -> str:
    return (FIXTURES / "scan_390_sample.json").read_text().replace(OLD_CONFIG, image_id)


class FakeResponse:
    def __init__(self, status_code=200, body=None, text=None, headers=None):
        self.status_code = status_code
        self.headers = headers or {}
        self._body = body
        self.text = text if text is not None else (json.dumps(body) if body is not None else "")

    def json(self):
        return self._body if self._body is not None else json.loads(self.text)


class FakeHttp:
    """Routes (METHOD, url-regex) to a response, a list of responses (consumed in order,
    the last one repeats) or a callable(url) -> response. Records every request."""

    def __init__(self):
        self.routes = []
        self.calls = []
        self.kwargs = []

    def on(self, method, pattern, response):
        self.routes.insert(0, (method, re.compile(pattern), response))   # later routes win
        return self

    def request(self, method, url, **kwargs):
        self.calls.append((method, url))
        self.kwargs.append(kwargs)
        for m, pattern, response in self.routes:
            if m == method and pattern.search(url):
                if isinstance(response, list):
                    response = response.pop(0) if len(response) > 1 else response[0]
                if isinstance(response, BaseException):
                    raise response
                return response(url) if callable(response) else response
        raise AssertionError(f"unexpected request {method} {url}")

    def posted(self):
        return [u for m, u in self.calls if m == "POST"]


class FakeClock:
    def __init__(self, start: str):
        self.t = datetime.fromisoformat(start.replace("Z", "+00:00")).astimezone(timezone.utc)

    def now(self):
        return self.t

    def sleep(self, seconds):
        self.t += timedelta(seconds=seconds)


def scan_build(number, started, image_url="blazemeter/taurus:unstable", result="SUCCESS", building=False):
    return {"number": number, "timestamp": ms(started), "result": None if building else result,
            "building": building,
            "actions": [{"parameters": [{"name": "IMAGE_URL", "value": image_url}]}, {}]}


def world(http=None, scans=(), image_config=NEW_CONFIG, manifest=NEW_MANIFEST, created=CREATED,
          master_log_digest=NEW_MANIFEST):
    """A FakeHttp with Docker Hub, the registry and taurus-community-master #14948 wired up."""
    http = http or FakeHttp()
    http.on("GET", r"hub\.docker\.com/v2/repositories/blazemeter/taurus/tags/unstable$",
            FakeResponse(body={"last_updated": PUSHED_AT}))
    http.on("GET", r"auth\.docker\.io/token", FakeResponse(body={"token": "t"}))
    http.on("GET", r"registry-1\.docker\.io/v2/blazemeter/taurus/manifests/unstable$",
            FakeResponse(body={"mediaType": "application/vnd.docker.distribution.manifest.v2+json",
                               "config": {"digest": image_config}},
                         headers={"Docker-Content-Digest": manifest}))
    http.on("GET", r"registry-1\.docker\.io/v2/blazemeter/taurus/blobs/",
            FakeResponse(body={"created": created}) if created else FakeResponse(404))
    http.on("GET", r"/job/prisma-cloud-ondemand-scan/api/json\?",
            FakeResponse(body={"builds": list(scans)}))
    http.on("GET", r"/job/taurus-community-master/api/json\?", FakeResponse(body={"builds": [
        {"number": 14948, "timestamp": ms("2026-12-03T12:30:36.480Z"), "duration": 1691411,
         "result": "SUCCESS", "building": False},
        {"number": 14947, "timestamp": ms("2026-12-03T07:30:13.683Z"), "duration": 1951000,
         "result": "SUCCESS", "building": False},
    ]}))
    http.on("GET", r"/job/taurus-community-master/14948/consoleText$", FakeResponse(text=(
        "[2026-12-03T12:58:45.718Z] master-2667583f-2026-12-03: digest: " + master_log_digest + " size: 7665\n"
        "[2026-12-03T12:58:45.719Z] unstable: digest: " + master_log_digest + " size: 7665\n")))
    return http


def scan_status(http, number, statuses):
    """Build-status sequence for scan #number: each item 'building' | 'SUCCESS' | 'FAILURE'."""
    started = "2026-12-04T08:00:00Z"
    http.on("GET", rf"/job/prisma-cloud-ondemand-scan/{number}/api/json\?", [
        FakeResponse(body={"number": number, "timestamp": ms(started), "building": s == "building",
                           "result": None if s == "building" else s}) for s in statuses])
    return http


def artifacts(http, number, csv=None, json_text=None, stem="taurus"):
    enc = stem.replace("@", "%40")
    http.on("GET", rf"/job/prisma-cloud-ondemand-scan/{number}/artifact/{re.escape(enc)}\.csv$",
            FakeResponse(text=csv) if csv is not None else FakeResponse(404))
    http.on("GET", rf"/job/prisma-cloud-ondemand-scan/{number}/artifact/{re.escape(enc)}\.json$",
            FakeResponse(text=json_text) if json_text is not None else FakeResponse(404))
    return http
