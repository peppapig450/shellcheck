from dataclasses import replace
from pathlib import Path
import json
import os
import sys
import tempfile
import unittest

from corpus import Case, Job, PROFILES, load_cases, load_expectations
from runner import classify, compare_observations, invoke_analyzer, normalize, process, run_static


def diagnostic(file="-", line=2):
    return {"file": file, "code": 2034, "line": line, "column": 1, "endLine": line,
            "endColumn": 2, "level": "warning", "message": "unused", "fix": None}


def outcome(*diagnostics):
    return {"status": "ok", "diagnostics": list(diagnostics)}


class RunnerTests(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name).resolve()
        self.case = Case("sample", "input.sh", b"x=1\n", ("stdin",), ("assignments",), "bash")
        self.job = Job(self.case, PROFILES["stdin"])

    def fake(self, name, output, status=0):
        path = self.root / name
        path.write_text("#!/bin/sh\nprintf '%s' " + "'" + output.replace("'", "'\"'\"'") + "'\n"
                        + f"exit {status}\n")
        path.chmod(0o700)
        return path

    def test_normalizes_primary_and_fix_paths_without_collapsing_basenames(self):
        first = diagnostic(str(self.root / "one" / "case.sh"), 3)
        first["fix"] = {"replacements": [{"file": str(self.root / "one" / "case.sh"), "line": 3}]}
        second = diagnostic(str(self.root / "two" / "case.sh"), 3)
        found = normalize({"comments": [second, first]}, self.root)
        self.assertEqual([d["file"] for d in found], ["one/case.sh", "two/case.sh"])
        self.assertEqual(found[0]["fix"]["replacements"][0]["file"], "one/case.sh")

    def test_compares_duplicate_and_fix_only_changes(self):
        old = diagnostic()
        new = {**old, "fix": {"replacements": [{"replacement": "echo"}]}}
        delta = compare_observations(outcome(old, old), outcome(old, new))
        self.assertEqual(delta, {"removed": [old], "added": [new]})
        self.assertEqual(compare_observations(outcome(old, new), outcome(new, old)), {"added": [], "removed": []})

    def test_retains_bad_json_and_exit_errors(self):
        malformed = invoke_analyzer(self.job, self.fake("bad", '{"comments":{}}'), 3)
        self.assertEqual(malformed["status"], "invalid-json")
        self.assertEqual(malformed["stdout"], '{"comments":{}}')
        failed = invoke_analyzer(self.job, self.fake("failed", "", 2), 3)
        self.assertEqual(failed["status"], "analyzer-error")
        self.assertIsNone(compare_observations(failed, outcome()))

    def test_times_out_and_reaps_a_process(self):
        observed = process([sys.executable, "-c", "import time; time.sleep(3)"], self.root, timeout=0.1)
        self.assertEqual(observed["status"], "timeout")
        self.assertLess(observed["seconds"], 2)

    def test_reuses_baseline_across_candidates_and_invalidates_inputs(self):
        base = self.fake("baseline", json.dumps({"comments": [diagnostic()]}), 1)
        c1 = self.fake("candidate-one", '{"comments":[]}')
        c2 = self.fake("candidate-two", json.dumps({"comments": [diagnostic()]}), 1)
        cache = self.root / "cache"

        cold = run_static([self.job], base, c1, {}, cache, workers=2)[0]
        warm = run_static([self.job], base, c2, {}, cache, workers=2)[0]
        self.assertFalse(cold["baseline_cached"])
        self.assertTrue(warm["baseline_cached"])
        self.assertTrue(cold["delta"]["removed"])
        self.assertFalse(warm["delta"]["removed"])

        changed = replace(self.job, case=replace(self.case, source=b"x=2\n"))
        self.assertFalse(run_static([changed], base, c2, {}, cache, workers=1)[0]["baseline_cached"])
        profile = replace(PROFILES["file"], args=())
        dependency_case = replace(self.case, dependencies=(("source.inc", b"x=1"),))
        file_job = Job(dependency_case, profile)
        self.assertFalse(run_static([file_job], base, c2, {}, cache, workers=1)[0]["baseline_cached"])
        dependency_case = replace(dependency_case, dependencies=(("source.inc", b"x=2"),))
        self.assertFalse(run_static([replace(file_job, case=dependency_case)], base, c2, {}, cache,
                                    workers=1)[0]["baseline_cached"])
        self.fake("baseline", '{"comments":[]}')
        self.assertFalse(run_static([self.job], base, c2, {}, cache, workers=1)[0]["baseline_cached"])

    def test_distinguishes_upstream_defects_regressions_and_unreviewed_changes(self):
        rule = {"diagnostic": [2034, 2, 1], "present": True, "modes": ["default"]}
        before, after = outcome(diagnostic()), outcome(diagnostic(line=3))
        findings = classify(self.job, before, after, [rule], compare_observations(before, after))
        self.assertEqual([f["classification"] for f in findings],
                         ["loss-of-previously-correct-behavior", "unresolved"])
        existing = classify(self.job, after, after, [rule], compare_observations(after, after))
        self.assertEqual(existing[0]["classification"], "existing-upstream-defect")
        improved = classify(self.job, after, before, [rule], compare_observations(after, before))
        self.assertEqual(improved[0]["classification"], "verified-improvement")

    def test_static_invocation_ignores_shellcheck_opts(self):
        spy = self.root / "spy"
        spy.write_text("#!/bin/sh\ncase \"${SHELLCHECK_OPTS-unset}\" in\n"
                       "unset) printf '%s' '{\"comments\": []}';;\n*) exit 2;;\nesac\n")
        spy.chmod(0o700)
        old = os.environ.get("SHELLCHECK_OPTS")
        try:
            os.environ["SHELLCHECK_OPTS"] = "--shell=sh"
            self.assertEqual(invoke_analyzer(self.job, spy, 3)["status"], "ok")
        finally:
            if old is None:
                os.environ.pop("SHELLCHECK_OPTS")
            else:
                os.environ["SHELLCHECK_OPTS"] = old

    def test_catalog_has_profiles_for_expectations_and_no_orphan_probes(self):
        cases = {case.id: case for case in load_cases()}
        static, runtime = load_expectations()
        self.assertTrue(set(static) | set(runtime) <= set(cases))
        for case in cases.values():
            self.assertTrue(set(case.profiles) <= set(PROFILES), case.id)
        for key, rules in static.items():
            modes = {PROFILES[name].mode for name in cases[key].profiles}
            for rule in rules:
                self.assertTrue(set(rule["modes"]) <= modes, (key, rule))
