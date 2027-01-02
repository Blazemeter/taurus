"""The deterministic appliers on small files (no git needed)."""
import pytest

from prisma_graph.fixes.appliers import (ApplyError, npm_override, os_only_upgrade, os_pin_bump, pip_constraint,
                                        requirements_pin)
from prisma_graph.state import Pinner
from prisma_graph.tests.fakes import FIXTURES


def req(tmp_path, text):
    (tmp_path / "requirements.txt").write_text(text)
    return tmp_path


def test_pin_bump_and_append(tmp_path):
    """A bump of an existing pin gets no marker; an appended (transitive) pin is a temporary fix
    and gets its `# remove ... when` marker (SKILL.md step 7). Was: appended with no marker."""
    wt = req(tmp_path, "a==1.0\n")
    requirements_pin(wt, "a", "1.1")
    _, detail = requirements_pin(wt, "b", "2.0", ["CVE-1"])
    assert (wt / "requirements.txt").read_text() == (
        "a==1.1\n"
        '# remove "b" when every package that requires b declares b >= 2.0 (CVE-1; transitive pin, pinners not verified)\n'
        "b==2.0\n")
    assert detail.endswith("(new transitive pin, removal marker added)")


def test_never_lowers_a_pin(tmp_path):
    wt = req(tmp_path, "a==2.8.0\n")
    with pytest.raises(ApplyError, match="master already has this fix"):
        requirements_pin(wt, "a", "2.7.0")


def test_compatible_release_is_a_cap(tmp_path):
    wt = req(tmp_path, "psutil~=7.2\n")
    with pytest.raises(ApplyError, match="outside the cap"):
        requirements_pin(wt, "psutil", "8.1.0")
    requirements_pin(wt, "psutil", "7.9.0")
    assert (wt / "requirements.txt").read_text() == "psutil>=7.9.0,<8\n"


def test_inline_comment_keeps_its_space(tmp_path):
    wt = req(tmp_path, "foo==1.0  # keep\n")
    requirements_pin(wt, "foo", "1.1")
    assert (wt / "requirements.txt").read_text() == "foo==1.1  # keep\n"


def test_pip_constraint_never_lowers(tmp_path):
    (tmp_path / "bzt/modules").mkdir(parents=True)
    (tmp_path / "bzt/modules/services.py").write_text("    pip_constraints = {\n        'setuptools': '79.0.1'\n    }\n")
    with pytest.raises(ApplyError):
        pip_constraint(tmp_path, "setuptools", "79.0.0")


def test_new_override_is_added_to_the_echo_list(tmp_path):
    (tmp_path / "Dockerfile").write_text(
        "RUN mkdir -p /root/.bzt/x \\\n && echo \"Applying Mocha dependency overrides for CVE fix (a)\" \\\n"
        " && printf '{\\n  \"overrides\": {\\n    \"a\": \"^1.0.0\"\\n  }\\n}\\n' > /root/.bzt/x/package.json\n")
    npm_override(tmp_path, "/root/.bzt/x", "b", "2.0.0")
    text = (tmp_path / "Dockerfile").read_text()
    assert "overrides for CVE fix (a, b)" in text and '\\"b\\": \\"^2.0.0\\"' not in text and '"b": "^2.0.0"' in text
    with pytest.raises(ApplyError, match="master already has"):
        npm_override(tmp_path, "/root/.bzt/x", "a", "0.9.0")


APT_PINS = """# libssl-dev=3.0.13-0ubuntu3.4 was the old pin
RUN apt-get update && \\
    apt-get install -y --no-install-recommends \\
        libssl3t64=1:3.0.13-0ubuntu3.4 \\
        libssl-dev=1:3.0.13-0ubuntu3.4 && \\
    rm -rf /var/lib/apt/lists/*
"""


def test_os_pin_bump_raises_each_exact_pin_and_never_lowers(tmp_path):
    (tmp_path / "Dockerfile").write_text(APT_PINS)
    files, detail = os_pin_bump(tmp_path, ["libssl-dev", "libssl3t64"], "1:3.0.13-0ubuntu3.6")
    text = (tmp_path / "Dockerfile").read_text()
    assert files == ["Dockerfile"] and "libssl3t64=1:3.0.13-0ubuntu3.4 -> libssl3t64=1:3.0.13-0ubuntu3.6" in detail
    assert "libssl3t64=1:3.0.13-0ubuntu3.6 \\\n" in text and "libssl-dev=1:3.0.13-0ubuntu3.6 &&" in text
    assert text.startswith("# libssl-dev=3.0.13-0ubuntu3.4 was")        # comments are not pins
    with pytest.raises(ApplyError, match="master already has this fix"):
        os_pin_bump(tmp_path, ["libssl3t64"], "1:3.0.13-0ubuntu3.5")
    assert (tmp_path / "Dockerfile").read_text() == text


def test_os_pin_bump_refuses_a_missing_or_glob_pin(tmp_path):
    (tmp_path / "Dockerfile").write_text("RUN apt-get install -y libfoo1=1.2* libbar\n")
    with pytest.raises(ApplyError, match="glob pin"):
        os_pin_bump(tmp_path, ["libfoo1"], "1.3")
    with pytest.raises(ApplyError, match="exactly one exact pin libbar=<version>, found 0"):
        os_pin_bump(tmp_path, ["libbar"], "1.3")


def test_os_pin_bump_keeps_a_quoted_pins_closing_quote_and_refuses_a_variable_pin(tmp_path):
    (tmp_path / "Dockerfile").write_text('RUN apt-get install -y "libfoo1=1.2-1" libbar=${BAR_VERSION}\n')
    os_pin_bump(tmp_path, ["libfoo1"], "1.2-3")
    assert '"libfoo1=1.2-3" libbar' in (tmp_path / "Dockerfile").read_text()
    with pytest.raises(ApplyError, match="pins a variable"):
        os_pin_bump(tmp_path, ["libbar"], "1.3")


def test_a_new_pip_constraint_gets_a_marker_a_raised_one_keeps_its_comments(tmp_path):
    (tmp_path / "bzt/modules").mkdir(parents=True)
    svc = tmp_path / "bzt/modules/services.py"
    svc.write_text("    pip_constraints = {\n        # keep me\n        'setuptools': '79.0.1'\n    }\n")
    _, raised = pip_constraint(tmp_path, "setuptools", "80.0.0")
    _, added = pip_constraint(tmp_path, "urllib3", "2.9.0", ["CVE-2"])
    assert not raised.endswith("removal marker added)") and added.endswith("removal marker added)")
    assert svc.read_text() == (
        "    pip_constraints = {\n        # keep me\n        'setuptools': '80.0.0',\n"
        '        # remove "urllib3" when every package that requires urllib3 declares urllib3 >= 2.9.0 (CVE-2; transitive pin,\n'
        "        #   pinners not verified)\n        'urllib3': '2.9.0'\n    }\n")


# build #20: semver at two Newman paths; postman-collection pins it too, at no flagged path
SEMVER_PINNERS = [Pinner(package="newman", version="6.2.3", spec="7.6.3"),
                  Pinner(package="postman-collection", version="4.4.0", spec="7.5.4"),
                  Pinner(package="postman-collection-transformer", version="4.1.8", spec="7.5.4")]
SEMVER_MARKER = (
    '# remove "semver" when newman, postman-collection and postman-collection-transformer all declare semver >= 7.8.6\n'
    "#   (CVE-2026-137201; every package in the newman tree that requires it, today: newman 6.2.3 -> 7.6.3,\n"
    "#   postman-collection 4.4.0 -> 7.5.4, postman-collection-transformer 4.1.8 -> 7.5.4)\n")


def dockerfile(tmp_path):
    (tmp_path / "Dockerfile").write_text((FIXTURES / "repo" / "Dockerfile").read_text())
    return tmp_path / "Dockerfile"


def test_npm_override_writes_the_removal_marker_naming_every_pinner(tmp_path):
    path = dockerfile(tmp_path)
    npm_override(tmp_path, "/root/.bzt/newman", "semver", "7.8.6", "6.2.3", SEMVER_PINNERS, ["CVE-2026-137201"])
    text = path.read_text()
    guard = "# Pre-seed Newman dependency overrides (CVE fix) only when Newman 6.2.3 is current\n"
    assert guard + SEMVER_MARKER + "RUN npm install newman --prefix /tmp/newman-check" in text
    # raising it again replaces the marker, never stacks a second one
    npm_override(tmp_path, "/root/.bzt/newman", "semver", "7.8.7", "6.2.3", SEMVER_PINNERS[:1], ["CVE-3"])
    text = path.read_text()
    assert text.count('# remove "semver"') == 1 and "postman-collection 4.4.0" not in text
    assert ('# remove "semver" when newman declares semver >= 7.8.7 (CVE-3; every package in the newman tree that requires\n'
            "#   it, today: newman 6.2.3 -> 7.6.3)\nRUN npm install newman") in text


def test_npm_override_without_pinners_says_they_are_not_verified(tmp_path):
    path = dockerfile(tmp_path)
    npm_override(tmp_path, "/root/.bzt/selenium-taurus/mocha", "glob", "14.0.6", cves=["CVE-4"])
    assert ("# Pre-seed Mocha dependency overrides (CVE fix for serialize-javascript)\n"
            '# remove "glob" when every package in the mocha tree that requires glob declares glob >= 14.0.6 (CVE-4; pinners\n'
            "#   not verified: list them from the resolved tree before removing)\n"
            "RUN mkdir -p /root/.bzt/selenium-taurus/mocha") in path.read_text()


def test_an_unpinned_only_upgrade_entry_gets_no_marker(tmp_path):
    path = dockerfile(tmp_path)
    before = path.read_text()
    os_only_upgrade(tmp_path, ["libfoo1"], "foo", ["CVE-5"], "1.2-0ubuntu1")
    added = set(path.read_text().splitlines()) - set(before.splitlines())
    assert added and not any("remove" in l.lower() for l in added)
