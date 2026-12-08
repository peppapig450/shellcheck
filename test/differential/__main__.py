"""Compare ShellCheck executables against the checked-in differential corpus."""

from collections import Counter
from fnmatch import fnmatchcase
from pathlib import Path
import argparse
import json
import os
import subprocess
import sys

from corpus import Case, Job, PROFILES, fixture_path, load_cases, load_expectations, with_flag
from probes import API_CLIENTS, run_api, run_runtime
from runner import analyzer_identity, executable, run_static


def positive(text):
    value = int(text)
    if value < 1:
        raise argparse.ArgumentTypeError("Must be at least 1")
    return value


def selection(parser):
    parser.add_argument("--suite", choices=("smoke", "regression", "adversarial", "all"))
    for flag in ("case", "feature", "dialect", "diagnostic"):
        parser.add_argument(f"--{flag}", action="append", default=[])
    parser.add_argument("--profile", choices=PROFILES, action="append", default=[])
    parser.add_argument("--mode", choices=("default", "full", "local", "none"), action="append", default=[])
    parser.add_argument("--tracked", type=Path, metavar="WORKTREE",
                        help="Use tracked shell scripts in this input worktree as a stdin corpus")


def execution(parser, timeout=12):
    parser.add_argument("--jobs", type=positive, default=min(4, os.cpu_count() or 1))
    parser.add_argument("--timeout", type=positive, default=timeout, metavar="SECONDS")
    parser.add_argument("--output", type=Path, metavar="JSON")


def parser():
    root = argparse.ArgumentParser(description=__doc__)
    commands = root.add_subparsers(dest="command", required=True)
    listing = commands.add_parser("list", help="List selected case/profile pairs")
    selection(listing)
    listing.add_argument("--json", action="store_true")
    for name in ("compare", "verify"):
        command = commands.add_parser(name, help="Compare two analyzers" if name == "compare" else
                                      "Check one analyzer against reviewed expectations")
        selection(command)
        execution(command)
        command.add_argument("--candidate", required=True, metavar="EXECUTABLE")
        command.add_argument("--shell", help="Override the analyzer dialect")
        command.add_argument("--enable", action="append", default=[], help="Enable optional checks")
        command.add_argument("--rerun-from", type=Path, metavar="REPORT",
                             help="Only rerun selected pairs with a failure or an unresolved delta")
        if name == "compare":
            command.add_argument("--baseline", required=True, metavar="EXECUTABLE")
            command.add_argument("--cache-dir", type=Path, default=Path.home() / ".cache/shellcheck-differential")
            command.add_argument("--no-cache", action="store_true")
            command.add_argument("--fail-on", choices=("regression", "unresolved"), default="regression")
    runtime = commands.add_parser("runtime", help="Run the reviewed shell probes")
    selection(runtime)
    execution(runtime)
    runtime.add_argument("--shell", action="append", default=[], metavar="DIALECT=EXECUTABLE")
    api = commands.add_parser("api", help="Compile and run compatibility clients against a built library")
    api.add_argument("--ghc", default="ghc")
    api.add_argument("--package-db", type=Path, action="append", required=True)
    api.add_argument("--probe", choices=API_CLIENTS, action="append")
    api.add_argument("--expect", choices=("compatible", "incompatible"), default="compatible")
    api.add_argument("--timeout", type=positive, default=120)
    api.add_argument("--output", type=Path)
    return root


def tracked_cases(worktree):
    worktree = worktree.resolve()
    paths = subprocess.check_output(["git", "-C", str(worktree), "ls-files", "-z"]).split(b"\0")
    for raw in paths:
        if not raw:
            continue
        name = os.fsdecode(raw)
        path = fixture_path(worktree, name)
        if not path.is_file():
            continue
        with path.open("rb") as stream:
            words = stream.readline(256).split()
            if not words or not words[0].startswith(b"#!"):
                continue
            shell = words[-1].rsplit(b"/", 1)[-1].removeprefix(b"#!")
            if shell not in (b"sh", b"bash", b"dash", b"ksh", b"bats"):
                continue
            stream.seek(0)
            yield Case("tracked/" + name, name, stream.read(), ("stdin",),
                       ("tracked",), shell.decode(), suites=("smoke",))


def select(args, cases):
    suite = args.suite or ("smoke" if args.tracked else "regression")
    codes = {int(code.upper().removeprefix("SC")) for code in args.diagnostic}
    for case in cases:
        if suite != "all" and suite not in case.suites:
            continue
        if args.case and not any(fnmatchcase(case.id, pattern) for pattern in args.case):
            continue
        if args.feature and not set(args.feature).intersection(case.features):
            continue
        if args.dialect and case.dialect not in args.dialect:
            continue
        if codes and not codes.intersection(case.diagnostics):
            continue
        for name in case.profiles:
            profile = PROFILES[name]
            if args.profile and name not in args.profile:
                continue
            if args.mode and profile.mode not in args.mode:
                continue
            yield Job(case, profile)


def write_report(args, **report):
    if args.output:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(json.dumps({"schema_version": 1, **report}, indent=2) + "\n")


def abnormal(row):
    return any(side and side["status"] != "ok" for side in (row["baseline"], row["candidate"]))


REGRESSIONS = {"loss-of-previously-correct-behavior", "introduction-of-new-incorrect-behavior",
               "unmet-expectation"}


def rerun_keys(path):
    report = json.loads(path.read_text())
    if report["schema_version"] != 1 or report["command"] not in ("compare", "verify"):
        raise ValueError("Unsupported rerun report")
    return {
        (r["case"], r["profile"]) for r in report["results"]
        if abnormal(r) or any(f["classification"] in REGRESSIONS | {"unresolved"} for f in r["findings"])
    }


def summarize_static(args, results):
    totals = Counter()
    for row in results:
        if abnormal(row):
            for role in ("baseline", "candidate"):
                side = row[role]
                if side and side["status"] != "ok":
                    print(f"{row['case']} [{row['profile']}] {role} {side['status']} ({side['exit']})")
            totals["errors"] += 1
        for finding in row["findings"]:
            kind = finding["classification"]
            totals[kind] += 1
            if kind != "existing-upstream-defect":
                code = (finding["rule"]["diagnostic"][0] if "rule" in finding
                        else finding["diagnostic"]["code"])
                print(f"{row['case']} [{row['profile']}] SC{code} {kind}")
    delta_count = sum(bool(row["delta"] and any(row["delta"].values())) for row in results)
    hits = sum(row["baseline_cached"] for row in results)
    reviewed = sum(bool(row["reviewed_rules"]) for row in results)
    print(f"{len(results)} case/profile pairs, {reviewed} with reviewed expectations, "
          f"{delta_count} changed, {hits} baseline cache hits")
    for kind, count in sorted(totals.items()):
        print(f"  {kind}: {count}")
    if totals["errors"]:
        return 2
    fail_on = REGRESSIONS | ({"unresolved"} if getattr(args, "fail_on", "") == "unresolved" else set())
    return int(any(totals[kind] for kind in fail_on))


def static(args, jobs, rules):
    if args.rerun_from:
        keys = rerun_keys(args.rerun_from)
        jobs = [job for job in jobs if job.key in keys]
        if not jobs:
            write_report(args, command=args.command, results=[])
            print("No previous failures in the selected cases")
            return 0
    overridden = bool(args.shell or args.enable)
    for option, values in (("--shell", [args.shell] if args.shell else []), ("--enable", args.enable)):
        for value in values:
            jobs = [with_flag(job, option, value) for job in jobs]
    if overridden:
        print("Using explicit analyzer overrides. Reviewed expectations apply to the original profiles.")
    candidate = executable(args.candidate)
    baseline = executable(args.baseline) if args.command == "compare" else None
    cache = args.cache_dir if baseline and not args.no_cache else None
    results = run_static(jobs, baseline, candidate, rules, cache, args.jobs, args.timeout, not overridden)
    write_report(args, command=args.command, baseline=analyzer_identity(baseline) if baseline else None,
                 candidate=analyzer_identity(candidate), results=results, expectations_applied=not overridden)
    return summarize_static(args, results)


def runtime(args, jobs, specs):
    cases = {job.case.id: job.case for job in jobs if job.case.id in specs}
    if not cases:
        raise ValueError("No reviewed runtime probes match the selection")
    shell_paths = {}
    for spec in args.shell:
        name, separator, path = spec.partition("=")
        if not separator or not name or not path:
            raise ValueError("Expected --shell DIALECT=EXECUTABLE")
        shell_paths[name] = path
    shells, results = run_runtime(list(cases.values()), specs, shell_paths, args.jobs, args.timeout)
    write_report(args, command="runtime", shells=shells, results=results)
    for row in results:
        print(f"{row['status']:5} {row['case']}")
    if any(row["status"] == "error" for row in results):
        return 2
    return int(any(row["status"] == "fail" for row in results))


def main(args):
    if args.command == "api":
        results = run_api(args.ghc, args.package_db, args.probe or list(API_CLIENTS), args.expect, args.timeout)
        write_report(args, command="api", results=results)
        for row in results:
            print(f"{row['probe']}: {row['outcome']}")
        if any(row["outcome"] == "error" for row in results):
            return 2
        return int(any(not row["matches_expected"] for row in results))

    jobs = list(select(args, sorted(tracked_cases(args.tracked), key=lambda c: c.id) if args.tracked else load_cases()))
    if not jobs:
        raise ValueError("No case/profile pairs match the selection")
    if args.command == "list":
        rows = [{"case": j.case.id, "profile": j.profile.name, "mode": j.profile.mode,
                 "dialect": j.case.dialect, "features": j.case.features,
                 "diagnostics": j.case.diagnostics} for j in jobs]
        if args.json:
            print(json.dumps(rows, indent=2))
        else:
            for row in rows:
                print(f"{row['case']} [{row['profile']}] {row['dialect']}")
        return 0
    rules, runtime_specs = load_expectations()
    if args.command == "runtime":
        return runtime(args, jobs, runtime_specs)
    return static(args, jobs, rules)


if __name__ == "__main__":
    try:
        sys.exit(main(parser().parse_args()))
    except (OSError, ValueError, KeyError, subprocess.SubprocessError) as error:
        print(f"shellcheck differential: {error}", file=sys.stderr)
        sys.exit(2)
