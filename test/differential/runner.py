"""Invoke analyzers, compare observations, and cache the baseline independently."""

from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import hashlib
import json
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time

from corpus import fixture_path

CACHE_SCHEMA = 1


def canonical(value):
    return json.dumps(value, sort_keys=True, ensure_ascii=True, separators=(",", ":")).encode()


def file_digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def executable(name):
    path = shutil.which(name)
    if path is None:
        raise ValueError(f"Executable not found: {name}")
    return Path(path).resolve()


def analyzer_identity(path):
    return {"path": str(path), "sha256": file_digest(path), "platform": sys.platform}


def process(argv, cwd, data=b"", timeout=12):
    start = time.monotonic()
    env = {"PATH": os.defpath, "LC_ALL": "C", "HOME": str(cwd)}
    try:
        child = subprocess.Popen(argv, cwd=cwd, env=env, stdin=subprocess.PIPE,
                                 stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                 start_new_session=os.name == "posix")
    except OSError as error:
        return {"status": "launch-error", "exit": None, "stdout": "", "stderr": str(error),
                "seconds": round(time.monotonic() - start, 6)}
    with child:
        try:
            stdout, stderr = child.communicate(data, timeout=timeout)
            status = "signal" if child.returncode < 0 else "exit"
        except subprocess.TimeoutExpired:
            if os.name == "posix":
                try:
                    os.killpg(child.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
            else:
                child.kill()
            stdout, stderr = child.communicate()
            status = "timeout"
    return {
        "status": status, "exit": child.returncode, "stdout": stdout.decode("utf-8", "replace"),
        "stderr": stderr.decode("utf-8", "replace"), "seconds": round(time.monotonic() - start, 6),
    }


def stage(case, directory):
    entry = fixture_path(directory, case.entry)
    entry.parent.mkdir(parents=True, exist_ok=True)
    entry.write_bytes(case.source)
    for name, content in case.dependencies:
        dependency = fixture_path(directory, name)
        dependency.parent.mkdir(parents=True, exist_ok=True)
        dependency.write_bytes(content)


def normalize_path(name, root):
    path = Path(name)
    if path.is_absolute() and path.is_relative_to(root):
        return path.relative_to(root).as_posix()
    return path.as_posix()


def normalize(payload, root):
    def location(item):
        return {**item, "file": normalize_path(item["file"], root)} if "file" in item else item

    comments = payload["comments"]
    if not isinstance(comments, list):
        raise ValueError("Expected a json1 comments array")
    result = []
    for raw in comments:
        if not isinstance(raw, dict):
            raise ValueError("Expected a diagnostic object")
        diagnostic = location(raw)
        fix = diagnostic.get("fix")
        if fix is not None:
            diagnostic["fix"] = {
                **fix, "replacements": [location(item) for item in fix["replacements"]],
            }
        result.append(diagnostic)
    return sorted(result, key=lambda d: (d["file"], d["line"], d["column"], d["code"], canonical(d)))


def invoke_analyzer(job, path, timeout):
    with tempfile.TemporaryDirectory(prefix="shellcheck-case-") as scratch:
        root = Path(scratch).resolve()
        if not job.profile.stdin:
            stage(job.case, root)
        entry = "-" if job.profile.stdin else job.case.entry
        args = ["--norc", "-f", "json1", *job.profile.args, entry]
        observation = process([path, *args], root, job.case.source if job.profile.stdin else b"", timeout)
        observation["args"] = args
        try:
            if observation["status"] == "exit" and observation["exit"] in (0, 1):
                observation["diagnostics"] = normalize(json.loads(observation["stdout"]), root)
                del observation["stdout"]
                observation["status"] = "ok"
            elif observation["status"] == "exit":
                observation["status"] = "analyzer-error"
        except (ValueError, KeyError, TypeError, AttributeError) as error:
            observation["status"] = "invalid-json"
            observation["error"] = str(error)
        return observation


def cache_key(job, identity, timeout):
    inputs = [(job.case.entry, job.case.source), *job.case.dependencies]
    key = {
        "schema": CACHE_SCHEMA, "analyzer": identity, "timeout": timeout,
        "stdin": job.profile.stdin, "args": job.profile.args, "path": os.defpath,
        "inputs": [(name, hashlib.sha256(data).hexdigest()) for name, data in inputs],
    }
    return hashlib.sha256(canonical(key)).hexdigest()


def baseline_observation(job, executable_path, identity, cache, timeout):
    if cache is None:
        return invoke_analyzer(job, executable_path, timeout), False
    target = cache / f"{cache_key(job, identity, timeout)}.json"
    try:
        saved = json.loads(target.read_text())
        if saved["status"] == "ok" and "diagnostics" in saved:
            return saved, True
    except (OSError, ValueError, KeyError, TypeError):
        pass
    observation = invoke_analyzer(job, executable_path, timeout)
    if observation["status"] == "ok":
        with tempfile.NamedTemporaryFile(dir=cache, delete=False) as temp:
            temporary = Path(temp.name)
            try:
                temp.write(canonical(observation))
                temp.close()
                temporary.replace(target)
            finally:
                temporary.unlink(missing_ok=True)
    return observation, False


def compare_observations(baseline, candidate):
    if baseline["status"] != "ok" or candidate["status"] != "ok":
        return None
    old, new = (Counter(canonical(d) for d in side["diagnostics"]) for side in (baseline, candidate))
    return {
        "removed": [json.loads(item) for item in sorted((old - new).elements())],
        "added": [json.loads(item) for item in sorted((new - old).elements())],
    }


def matches(diagnostic, selector, entry):
    fields = "code", "line", "column"
    return diagnostic["file"] == entry and all(
        diagnostic[field] == value for field, value in zip(fields, selector)
    )


def classify(job, baseline, candidate, rules, delta):
    if candidate["status"] != "ok" or (baseline is not None and baseline["status"] != "ok"):
        return []
    entry = "-" if job.profile.stdin else job.case.entry
    before = baseline["diagnostics"] if baseline else None
    after = candidate["diagnostics"]
    findings = []
    covered = {"removed": set(), "added": set()}
    for rule in rules:
        if job.profile.mode not in rule["modes"]:
            continue
        selector = rule["diagnostic"]
        old = None if before is None else any(matches(d, selector, entry) for d in before)
        new = any(matches(d, selector, entry) for d in after)
        expected = rule["present"]
        if old == new:
            if new != expected:
                findings.append({"classification": "existing-upstream-defect", "rule": rule})
            continue
        if new == expected:
            if old is None:
                continue
            classification = rule.get("classification") or (
                "verified-improvement" if expected else "removal-of-previously-incorrect-behavior"
            )
        elif old is None:
            classification = "unmet-expectation"
        else:
            classification = ("loss-of-previously-correct-behavior" if expected
                              else "introduction-of-new-incorrect-behavior")
        findings.append({"classification": classification, "rule": rule})
        if delta:
            for direction, diagnostics in delta.items():
                covered[direction].update(i for i, d in enumerate(diagnostics) if matches(d, selector, entry))
    if delta:
        for direction, diagnostics in delta.items():
            for i, diagnostic in enumerate(diagnostics):
                if i not in covered[direction]:
                    findings.append({
                        "classification": "unresolved", "direction": direction,
                        "diagnostic": diagnostic,
                    })
    return findings


def run_static(jobs, baseline, candidate, rules, cache=None, workers=4, timeout=12, apply_rules=True):
    if cache is not None:
        cache.mkdir(parents=True, exist_ok=True)
    identity = analyzer_identity(baseline) if baseline else None
    rows = {}
    with ThreadPoolExecutor(max_workers=workers) as pool:
        for job in jobs:
            old = pool.submit(baseline_observation, job, baseline, identity, cache, timeout) if baseline else None
            new = pool.submit(invoke_analyzer, job, candidate, timeout)
            rows[job.key] = (job, old, new)
        results = []
        for key in sorted(rows):
            job, old, new = rows[key]
            base, hit = old.result() if old else (None, False)
            current = new.result()
            delta = compare_observations(base, current) if base else None
            case_rules = [
                rule for rule in rules.get(job.case.id, [])
                if apply_rules and job.profile.mode in rule["modes"]
            ]
            results.append({
                "case": job.case.id, "profile": job.profile.name, "mode": job.profile.mode,
                "dialect": job.case.dialect, "reviewed_rules": len(case_rules),
                "baseline": base, "candidate": current, "baseline_cached": hit, "delta": delta,
                "findings": classify(job, base, current, case_rules, delta),
                "input_sha256": hashlib.sha256(job.case.source).hexdigest(),
                "dependencies": {
                    name: hashlib.sha256(data).hexdigest() for name, data in job.case.dependencies
                },
            })
    return results
