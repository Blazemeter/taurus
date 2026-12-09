"""HTTP clients for Jenkins and the Docker registry.

Writes are guarded inside the client (JenkinsClient.trigger calls the WriteGuard), so a
node cannot make an outward-facing call without passing the guard. The transport is
anything with requests.Session's `request(method, url, **kwargs)`; tests pass a fake.
Credentials are sent as auth and never put in URLs or error messages.
"""
from __future__ import annotations

import re
from datetime import datetime, timezone
from typing import Any, Callable, Dict, Optional, Tuple
from urllib.parse import quote, urlencode

from prisma_graph.guard import Action, WriteGuard
from prisma_graph.state import ImageRef

TIMEOUT_S = 60
GET_RETRIES = 3            # attempts for an idempotent GET on a transient error
RETRY_BACKOFF_S = 2        # 2s, then 4s


class HttpError(RuntimeError):
    def __init__(self, status: int, method: str, url: str):
        self.status = status
        super().__init__(f"HTTP {status} on {method} {url}")


def is_transient(exc: BaseException) -> bool:
    """A failure worth retrying: 5xx, 429, or a network error (requests' errors are OSErrors)."""
    if isinstance(exc, HttpError):
        return exc.status == 429 or exc.status >= 500
    return isinstance(exc, OSError)


class RegistryUnavailable(RuntimeError):
    """The registry digest could not be resolved (rate limit, auth, network)."""


def parse_time(value: str) -> datetime:
    """ISO-8601 with Z and up to nanoseconds (Docker's `created`) -> aware datetime."""
    value = value.strip().replace("Z", "+00:00")
    main, sep, rest = value.partition(".")
    if sep:  # trim fractional seconds to microseconds, keep the offset
        fraction = re.match(r"\d*", rest).group()
        value = f"{main}.{fraction[:6]}{rest[len(fraction):]}"
    parsed = datetime.fromisoformat(value)
    return parsed if parsed.tzinfo else parsed.replace(tzinfo=timezone.utc)


def from_millis(ms: int) -> datetime:
    return datetime.fromtimestamp(ms / 1000, timezone.utc)


class _Base:
    def __init__(self, http, sleep: Callable[[float], None] = lambda s: None):
        self.http = http
        self.sleep = sleep

    def _request(self, method: str, url: str, ok_404: bool = False, idempotent: bool = False, **kwargs):
        """One request; a GET (or a POST marked idempotent, e.g. a query API) is retried on
        transient errors. Other POSTs never are: they may have landed."""
        kwargs.setdefault("timeout", TIMEOUT_S)
        attempts = GET_RETRIES if method == "GET" or idempotent else 1
        for attempt in range(1, attempts + 1):
            try:
                resp = self.http.request(method, url, **kwargs)
                if ok_404 and resp.status_code == 404:
                    return None
                if resp.status_code >= 400:
                    raise HttpError(resp.status_code, method, url)
                return resp
            except (HttpError, OSError) as exc:
                if attempt == attempts or not is_transient(exc):
                    raise
                self.sleep(RETRY_BACKOFF_S * attempt)


class JenkinsClient(_Base):
    def __init__(self, http, base_url: str, auth: Callable[[], Tuple[str, str]], guard: WriteGuard,
                 sleep: Callable[[float], None] = lambda s: None):
        super().__init__(http, sleep)
        self.base_url = base_url.rstrip("/")
        self._auth = auth          # called per request, so missing credentials fail at use, not at startup
        self.guard = guard

    def job_url(self, job: str) -> str:
        return f"{self.base_url}/job/{quote(job)}"

    def build_url(self, job: str, number: int) -> str:
        return f"{self.job_url(job)}/{number}/"

    def console_url(self, job: str, number: int) -> str:
        return f"{self.build_url(job, number)}console"

    def _get_json(self, url: str, tree: Optional[str] = None) -> Any:
        if tree:
            url = f"{url}?{urlencode({'tree': tree})}"
        return self._request("GET", url, auth=self._auth()).json()

    def builds(self, job: str, fields: str, limit: int = 50) -> list:
        """Most recent builds first, each with the requested fields."""
        data = self._get_json(f"{self.job_url(job)}/api/json", tree=f"builds[{fields}]{{0,{limit}}}")
        return data.get("builds", [])

    def build(self, job: str, number: int, fields: str) -> dict:
        return self._get_json(f"{self.build_url(job, number)}api/json", tree=fields)

    def queue_item(self, queue_url: str) -> dict:
        # the URL comes from a Location header: never send credentials to another host
        if not queue_url.startswith(self.base_url + "/"):
            raise RuntimeError(f"queue URL {queue_url} is not on {self.base_url}; refusing to send credentials")
        return self._get_json(queue_url.rstrip("/") + "/api/json")

    def artifact_text(self, job: str, number: int, name: str) -> Optional[str]:
        """An archived artifact's text, or None if the build has no such artifact."""
        url = f"{self.build_url(job, number)}artifact/{quote(name, safe='')}"
        resp = self._request("GET", url, ok_404=True, auth=self._auth())
        return None if resp is None else resp.text

    def console_text(self, job: str, number: int) -> str:
        return self._request("GET", f"{self.build_url(job, number)}consoleText", auth=self._auth()).text

    def trigger(self, job: str, params: Dict[str, str]) -> str:
        """Queue a parameterised build (guarded). Returns the queue item URL (Location header)."""
        self.guard.require(Action.JENKINS_TRIGGER, f"{job} {urlencode(params)}")
        url = f"{self.job_url(job)}/buildWithParameters?{urlencode(params)}"
        resp = self._request("POST", url, auth=self._auth(), allow_redirects=False)
        location = resp.headers.get("Location") or resp.headers.get("location")
        if not location:
            raise RuntimeError(f"{job}: trigger returned HTTP {resp.status_code} without a Location header")
        return location


MANIFEST_ACCEPT = ", ".join([
    "application/vnd.oci.image.index.v1+json",
    "application/vnd.docker.distribution.manifest.list.v2+json",
    "application/vnd.docker.distribution.manifest.v2+json",
    "application/vnd.oci.image.manifest.v1+json",
])
INDEX_TYPES = ("application/vnd.oci.image.index.v1+json",
               "application/vnd.docker.distribution.manifest.list.v2+json")


class RegistryClient(_Base):
    """Docker Hub: tag metadata and the registry's view of an image.

    Queries go straight to registry-1.docker.io, never through a pull mirror, which is
    what makes the digest trustworthy for the freshness gate.
    """

    HUB = "https://hub.docker.com/v2/repositories"
    AUTH = "https://auth.docker.io/token"
    REGISTRY = "https://registry-1.docker.io/v2"

    def tag_last_updated(self, repository: str, tag: str) -> datetime:
        data = self._request("GET", f"{self.HUB}/{repository}/tags/{tag}").json()
        return parse_time(data["last_updated"])

    def _token(self, repository: str) -> str:
        url = f"{self.AUTH}?{urlencode({'service': 'registry.docker.io', 'scope': f'repository:{repository}:pull'})}"
        return self._request("GET", url).json()["token"]

    def image(self, repository: str, reference: str) -> ImageRef:
        """Manifest digest (linux/amd64), config digest and `created` of repository:reference.

        Raises RegistryUnavailable when the digests cannot be resolved; a missing
        `created` is returned as None (the caller reports it as inconclusive).
        """
        try:
            headers = {"Authorization": f"Bearer {self._token(repository)}"}
            resp = self._request("GET", f"{self.REGISTRY}/{repository}/manifests/{reference}",
                                 headers={**headers, "Accept": MANIFEST_ACCEPT})
            body = resp.json()
            top_digest = resp.headers.get("Docker-Content-Digest") or resp.headers.get("docker-content-digest")
            index_digest = None
            if body.get("mediaType") in INDEX_TYPES or "manifests" in body:
                index_digest = top_digest
                child = _amd64_child(body)
                manifest_digest = child["digest"]
                body = self._request("GET", f"{self.REGISTRY}/{repository}/manifests/{manifest_digest}",
                                     headers={**headers, "Accept": MANIFEST_ACCEPT}).json()
            else:
                manifest_digest = top_digest
            config_digest = body["config"]["digest"]
        except (HttpError, OSError, KeyError, ValueError, StopIteration) as exc:
            raise RegistryUnavailable(f"{repository}:{reference}: {exc}") from exc
        if not manifest_digest:
            raise RegistryUnavailable(f"{repository}:{reference}: no Docker-Content-Digest header")

        created = None
        try:
            blob = self._request("GET", f"{self.REGISTRY}/{repository}/blobs/{config_digest}", headers=headers).json()
            created = parse_time(blob["created"])
        except (HttpError, OSError, KeyError, ValueError):
            pass   # created stays None; identify_master_build reports it
        return ImageRef(manifest_digest=manifest_digest, config_digest=config_digest,
                        index_digest=index_digest, created=created)


def _amd64_child(index: dict) -> dict:
    """linux/amd64 entry of a multi-arch index, skipping attestation entries (unknown/unknown)."""
    return next(m for m in index["manifests"]
                if m.get("platform", {}).get("architecture", "amd64") == "amd64"
                and m.get("platform", {}).get("os", "linux") == "linux")


class WebClient(_Base):
    """Read-only lookups against public services (npm registry, PyPI, OSV, GitHub).
    The GitHub token is sent to api.github.com only, never to any other host."""

    GITHUB_API = "https://api.github.com/"

    def __init__(self, http, sleep: Callable[[float], None] = lambda s: None,
                 github_token: Callable[[], Optional[str]] = lambda: None):
        super().__init__(http, sleep)
        self._github_token = github_token

    def _headers(self, url: str, headers: Optional[dict]) -> dict:
        out = dict(headers or {})
        token = self._github_token() if url.startswith(self.GITHUB_API) else None
        if token:
            out["Authorization"] = f"Bearer {token}"
        return out

    def get_json(self, url: str, headers: Optional[dict] = None, ok_404: bool = False, timeout: int = TIMEOUT_S):
        resp = self._request("GET", url, ok_404=ok_404, headers=self._headers(url, headers), timeout=timeout)
        return None if resp is None else resp.json()

    def get_bytes(self, url: str, ok_404: bool = False, timeout: int = TIMEOUT_S,
                  authenticated: bool = True) -> Optional[bytes]:
        headers = self._headers(url, None) if authenticated else {}
        resp = self._request("GET", url, ok_404=ok_404, headers=headers, timeout=timeout)
        return None if resp is None else resp.content

    def download(self, url: str, dest, timeout: int = 900) -> None:
        """Stream a large file to `dest` (e.g. a 220 MB SDK tarball) without holding it in memory."""
        resp = self._request("GET", url, headers=self._headers(url, None), timeout=timeout, stream=True)
        with open(dest, "wb") as fh:
            for chunk in resp.iter_content(chunk_size=1 << 20):
                fh.write(chunk)

    def query_json(self, url: str, body: dict):
        """POST to a read-only query API (OSV): safe to retry."""
        return self._request("POST", url, idempotent=True, json=body, headers=self._headers(url, None)).json()


class GithubClient(_Base):
    """Pull requests on the configured repository. Creating one is guarded (`pull_request`);
    the token goes to api.github.com only and never appears in a URL or a message."""

    API = "https://api.github.com"

    def __init__(self, http, repo: str, token: Callable[[], Optional[str]], guard: WriteGuard,
                 sleep: Callable[[float], None] = lambda s: None):
        super().__init__(http, sleep)
        self.repo, self._token, self.guard = repo, token, guard

    def _headers(self) -> dict:
        token = self._token()
        if not token:
            raise RuntimeError("GITHUB_TOKEN is not set")
        return {"Authorization": f"Bearer {token}", "Accept": "application/vnd.github+json"}

    def open_pr_for(self, branch: str) -> Optional[dict]:
        owner = self.repo.split("/")[0]
        url = f"{self.API}/repos/{self.repo}/pulls?{urlencode({'state': 'open', 'head': f'{owner}:{branch}'})}"
        pulls = self._request("GET", url, headers=self._headers()).json()
        return pulls[0] if pulls else None

    def create_pr(self, head: str, base: str, title: str, body: str, draft: bool = False) -> dict:
        self.guard.require(Action.PULL_REQUEST, f"{head} -> {base}")
        url = f"{self.API}/repos/{self.repo}/pulls"
        payload = {"title": title, "head": head, "base": base, "body": body}
        if draft:
            payload["draft"] = True
        return self._request("POST", url, headers=self._headers(), json=payload).json()

    def add_labels(self, number: int, labels: list) -> None:
        """Adds labels to a PR (the issues API); part of opening it, so guarded the same way."""
        self.guard.require(Action.PULL_REQUEST, f"label #{number}")
        url = f"{self.API}/repos/{self.repo}/issues/{number}/labels"
        # adding a label already there changes nothing: safe to retry
        self._request("POST", url, idempotent=True, headers=self._headers(), json={"labels": labels})


class SlackClient(_Base):
    """Posts the run's one notification (chat.postMessage). Guarded (`slack`); the bot token goes
    to slack.com only and never appears in a URL or a message. Never retried: a post may have landed."""

    URL = "https://slack.com/api/chat.postMessage"

    def __init__(self, http, token: Callable[[], Optional[str]], channel: Callable[[], Optional[str]],
                 guard: WriteGuard, sleep: Callable[[float], None] = lambda s: None):
        super().__init__(http, sleep)
        self._token, self._channel, self.guard = token, channel, guard

    def post(self, blocks: list, text: str) -> None:
        self.guard.require(Action.SLACK)
        token, channel = self._token(), self._channel()
        if not token or not channel:
            raise RuntimeError("SLACK_BOT_TOKEN / SLACK_SPARTA_CHANNEL_ID is not set")
        resp = self._request("POST", self.URL, headers={"Authorization": f"Bearer {token}",
                                                         "Content-type": "application/json; charset=utf-8"},
                             json={"channel": channel, "unfurl_links": False, "text": text, "blocks": blocks})
        body = resp.json()
        if not body.get("ok"):
            raise RuntimeError(f"Slack refused the post: {body.get('error', 'no error given')}")
