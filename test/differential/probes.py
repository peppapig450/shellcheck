"""Opt-in runtime shell and Haskell-library probes."""

from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import tempfile

from corpus import ROOT
from runner import executable, process, stage


def run_runtime(cases, specs, shell_paths, workers, timeout):
    shells = {}
    for name in sorted({specs[case.id]["shell"] for case in cases}):
        try:
            path = executable(shell_paths.get(name, name))
        except ValueError as error:
            if name in shell_paths:
                raise
            shells[name] = {"unavailable": str(error)}
            continue
        with tempfile.TemporaryDirectory(prefix="sc-shell-version-") as cwd:
            version = process([path, "--version"], Path(cwd), timeout=timeout)
        shells[name] = {"path": str(path), "version": (version["stdout"] or version["stderr"]).strip()}

    def run(case):
        spec = specs[case.id]
        shell = shells[spec["shell"]]
        if "unavailable" in shell:
            return {"case": case.id, "status": "skip", "reason": shell["unavailable"]}
        with tempfile.TemporaryDirectory(prefix="sc-runtime-") as scratch:
            cwd = Path(scratch)
            stage(case, cwd)
            args = [case.entry]
            if "postlude" in spec:
                args = ["-c", case.source.decode() + "\n" + spec["postlude"]]
            result = process([shell["path"], *args], cwd, timeout=timeout)
        mismatches = {
            key: {"expected": spec[key], "actual": result[key]}
            for key in ("exit", "stdout", "stderr") if key in spec and result[key] != spec[key]
        }
        verdict = "error" if result["status"] != "exit" else "fail" if mismatches else "pass"
        return {"case": case.id, "shell": spec["shell"], "status": verdict,
                "observation": result, "mismatches": mismatches}

    with ThreadPoolExecutor(max_workers=workers) as pool:
        return shells, list(pool.map(run, cases))


API_CLIENTS = {
    "positional": "ClientPositional.hs",
    "record": "ClientRecord.hs",
}


def run_api(ghc, databases, probes, expect, timeout):
    compiler = executable(ghc)
    args = [flag for db in databases for flag in ("-package-db", str(db.resolve()))]
    for db in databases:
        if not db.is_dir():
            raise ValueError(f"Package database directory does not exist: {db}")
    results = []
    for name in probes:
        source = ROOT / "api" / API_CLIENTS[name]
        with tempfile.TemporaryDirectory(prefix="sc-api-") as scratch:
            cwd = Path(scratch)
            compile_result = process(
                [compiler, *args, "-package", "ShellCheck", "-outputdir", str(cwd),
                 "-o", str(cwd / "client"), str(source)], cwd, timeout=timeout,
            )
            run_result = None
            if compile_result["status"] == "exit" and compile_result["exit"] == 0:
                run_result = process([cwd / "client"], cwd, timeout=timeout)
        if compile_result["status"] != "exit" or (run_result and run_result["status"] != "exit"):
            outcome = "error"
        elif compile_result["exit"] != 0:
            outcome = "compile-failure"
        elif run_result["exit"] != 0:
            outcome = "runtime-failure"
        else:
            outcome = "compatible"
        expected = {"compatible"} if expect == "compatible" else {
            "positional": {"compile-failure"}, "record": {"runtime-failure"},
        }[name]
        matches_expected = outcome in expected
        if matches_expected and expect == "incompatible":
            if name == "positional":
                matches_expected = "CFGParameters" in compile_result["stderr"]
            else:
                matches_expected = "Missing field in record construction cfShellType" in run_result["stderr"]
        results.append({"probe": name, "outcome": outcome, "expected": sorted(expected),
                        "matches_expected": matches_expected, "compile": compile_result, "run": run_result})
    return results
