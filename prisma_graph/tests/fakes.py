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
    def __init__(self, status_code=200, body=None, text=None, headers=None, content=None):
        self.status_code = status_code
        self.headers = headers or {}
        self._body = body
        self.text = text if text is not None else (json.dumps(body) if body is not None else "")
        self.content = content if content is not None else self.text.encode()

    def json(self):
        return self._body if self._body is not None else json.loads(self.text)

    def iter_content(self, chunk_size=1):
        for i in range(0, len(self.content), chunk_size):
            yield self.content[i:i + chunk_size]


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
        if method == "POST" and url == "https://api.osv.dev/v1/query":
            body = kwargs["json"]
            key = (body["package"]["name"], body["version"])
            return FakeResponse(body={"vulns": getattr(self, "osv_answers", {}).get(key, [])})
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
    # the sample's OS row (scan #390): Ubuntu releases the fix only in an ESM pocket
    http.on("GET", r"ubuntu\.com/security/cves/CVE-2025-3887\.json$", FakeResponse(body={"packages": [
        {"name": "gst-plugins-bad1.0", "statuses": [{"release_codename": "noble", "status": "released",
                                                     "description": "1.24.2-1ubuntu4+esm1", "pocket": "esm-apps"}]}]}))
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


class FakeRun:
    """Stands in for subprocess.run. Unscripted calls fail loudly: tests never start real
    processes. `lockfiles` maps a tuple of npm packages to the lockfile `packages` map the
    simulated `npm install --package-lock-only` writes."""

    def __init__(self, lockfiles=None, fail=None):
        self.lockfiles = lockfiles or {}
        self.fail = fail
        self.calls = []

    def __call__(self, cmd, cwd=None, **kwargs):
        import subprocess
        from pathlib import Path
        manifest = json.loads(Path(cwd, "package.json").read_text())
        self.calls.append((list(cmd), manifest))
        if cmd[:5] != ["npx", "--yes", "npm@11", "install", "--package-lock-only"]:
            raise AssertionError(f"unexpected subprocess {cmd}")
        if self.fail:
            return subprocess.CompletedProcess(cmd, 1, "", self.fail)
        packages = tuple(a for a in cmd[5:] if not a.startswith("-"))
        if packages not in self.lockfiles:
            raise AssertionError(f"no scripted lockfile for {packages}")
        Path(cwd, "package-lock.json").write_text(json.dumps({"packages": self.lockfiles[packages]}))
        return subprocess.CompletedProcess(cmd, 0, "", "")


def npm_registry(http, name, versions, times=None):
    """Abbreviated + full registry documents for an npm package."""
    from urllib.parse import quote
    url = re.escape("https://registry.npmjs.org/" + quote(name, safe="@")) + "$"
    def respond(u, _versions=versions, _times=times or {}):
        return FakeResponse(body={"versions": {v: {} for v in _versions}, "time": _times})
    http.on("GET", url, respond)
    return http


def osv(http, answers):
    """answers: {(name, version): [vuln, ...]} returned by POST api.osv.dev/v1/query."""
    http.osv_answers = answers
    return http


class FakeLLM:
    """Stands in for a chat model. `answers` maps a node name to the pydantic object (or dict)
    its structured call returns; an unscripted node raises, so tests never reach a real model."""

    def __init__(self, answers=None):
        self.answers = answers or {}
        self.calls = []

    def __call__(self, node):
        return _FakeModel(self, node)


class _FakeModel:
    def __init__(self, owner, node):
        self.owner, self.node = owner, node

    def bind_tools(self, tools):
        """Tool-calling: answers[node] is a list of AIMessages returned one per call."""
        owner, node = self.owner, self.node

        class _Bound:
            def invoke(self, messages):
                owner.calls.append((node, list(messages)))
                script = owner.answers.get(node)
                if isinstance(script, BaseException):
                    raise script
                if not script:
                    raise AssertionError(f"no scripted LLM turn left for node {node!r}")
                return script.pop(0)
        return _Bound()

    def with_structured_output(self, schema, **kwargs):
        owner, node = self.owner, self.node

        class _Runnable:
            def invoke(self, messages):
                owner.calls.append((node, messages))
                if node not in owner.answers:
                    raise AssertionError(f"no scripted LLM answer for node {node!r}")
                answer = owner.answers[node]
                if isinstance(answer, BaseException):
                    raise answer
                return answer if isinstance(answer, schema) else schema.model_validate(answer)
        return _Runnable()


class Shell:
    """A subprocess runner for fixing tests: real `git` (against temp repos), everything else
    routed to scripted handlers {first-arg-or-prefix: callable(cmd, cwd) -> (code, output)}."""

    def __init__(self, handlers=None):
        self.handlers = handlers or {}
        self.calls = []

    def __call__(self, cmd, cwd=None, **kwargs):
        import subprocess
        self.calls.append(list(cmd))
        if cmd[0] == "git":
            return subprocess.run(cmd, cwd=cwd, **kwargs)
        for key, handler in self.handlers.items():
            if " ".join(cmd).startswith(key):
                code, out = handler(cmd, cwd)
                return subprocess.CompletedProcess(cmd, code, out, "")
        raise AssertionError(f"unexpected subprocess {cmd}")


def git_repo(tmp_path, files):
    """A bare origin with one commit on master holding `files` {path: text}, and a clone of it."""
    import subprocess
    from pathlib import Path
    origin, clone = tmp_path / "origin.git", tmp_path / "repo"
    env_args = ["-c", "user.name=t", "-c", "user.email=t@example.com"]
    subprocess.run(["git", "init", "-q", "--bare", "-b", "master", str(origin)], check=True)
    subprocess.run(["git", "clone", "-q", str(origin), str(clone)], check=True, capture_output=True)
    for rel, text in files.items():
        (clone / rel).parent.mkdir(parents=True, exist_ok=True)
        (clone / rel).write_text(text)
    for args in (["checkout", "-q", "-b", "master"], ["add", "-A"], [*env_args, "commit", "-qm", "base"],
                 ["push", "-q", "origin", "master"], ["config", "user.name", "t"],
                 ["config", "user.email", "t@example.com"]):
        subprocess.run(["git", *args], cwd=clone, check=True, capture_output=True)
    (clone / ".gitignore").write_text(".worktrees\n")
    return Path(clone)


def ruby_world(http=None, rubies=("3.4.14", "3.4.15"), bundled_json="2.19.9", gems=("2.19.8", "2.19.9")):
    """Fake ruby-build / ruby source / rubygems answers for the target checks (fixes/targets.py)."""
    http = http or FakeHttp()
    http.on("GET", r"rbenv/ruby-build/contents/share/ruby-build/",
            lambda u: FakeResponse(body={"name": u.rsplit("/", 1)[-1]}) if u.rsplit("/", 1)[-1] in rubies
            else FakeResponse(status_code=404))
    http.on("GET", r"raw\.githubusercontent\.com/ruby/ruby/", FakeResponse(status_code=404))   # later routes win
    http.on("GET", r"raw\.githubusercontent\.com/ruby/ruby/[^/]+/ext/json/lib/json/version\.rb",
            FakeResponse(content=f"module JSON\n  VERSION = '{bundled_json}'\nend\n".encode()))
    http.on("GET", r"rubygems\.org/api/v1/versions/json\.json", FakeResponse(body=[{"number": v} for v in gems]))
    return http
