"""The deterministic appliers on small files (no git needed)."""
import pytest

from prisma_graph.fixes.appliers import ApplyError, npm_override, pip_constraint, requirements_pin


def req(tmp_path, text):
    (tmp_path / "requirements.txt").write_text(text)
    return tmp_path


def test_pin_bump_and_append(tmp_path):
    wt = req(tmp_path, "a==1.0\n")
    requirements_pin(wt, "a", "1.1")
    requirements_pin(wt, "b", "2.0")
    assert (wt / "requirements.txt").read_text() == "a==1.1\nb==2.0\n"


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
