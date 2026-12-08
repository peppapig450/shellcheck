"""Replay the archived audits using the consolidated invocation path."""

from ast import literal_eval
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import argparse
import gzip
import hashlib
import json

from corpus import ROOT, Job, PROFILES, load_cases
from runner import canonical, executable, invoke_analyzer

EVIDENCE = ROOT / "evidence"
ARCHIVE_MODES = {"default": "file", "false": "none", "local": "local"}


def read_archive(name):
    return json.loads(gzip.decompress((EVIDENCE / f"{name}.json.gz").read_bytes()))


def focused_entries(name, role_prefixes):
    for line in (EVIDENCE / f"{name}-runtime.txt").read_text().splitlines():
        if not line.startswith(" "):
            case = line
            continue
        for role, prefix in role_prefixes.items():
            if line.startswith(prefix):
                yield case, role, literal_eval(line[line.index("["):])


def replay(args):
    cases = {case.id: case for case in load_cases()}
    matrices = {case.legacy_name: case for case in cases.values() if case.legacy_name}
    digests = json.loads((EVIDENCE / "matrices.json").read_text())
    for generation, prefix in (("first", "matrix "), ("reaudit", "new matrix ")):
        rows = sorted((name, case.source.decode()) for name, case in matrices.items() if name.startswith(prefix))
        if hashlib.sha256(canonical(rows)).hexdigest() != digests[generation]:
            raise ValueError(f"Generated {generation} payloads differ from the originals")

    analyzers = {
        key: executable(getattr(args, key))
        for key in ("baseline", "first_baseline", "first_attempt", "reaudit_candidate")
    }
    counter = Counter()
    requests = []

    def register(audit, case, profile, role, expected, projection):
        counter[audit] += 1
        requests.append((audit, Job(case, PROFILES[profile]), role, expected, projection))

    for name, script, (old, new) in read_archive("first"):
        case = matrices.get(name) or cases["first/" + name]
        if case.source != script.encode():
            raise ValueError(f"First audit script changed: {name}")
        register("first-static", case, "stdin", "first_baseline", old, "first")
        register("first-static", case, "stdin", "first_attempt", new, "first")

    for name, mode, observations in read_archive("reaudit"):
        if name in matrices:
            case, profile = matrices[name], "stdin"
        else:
            key = "first/" + name.removeprefix("prior-") if name.startswith("prior-") else "reaudit/" + name
            case, profile = cases[key], ARCHIVE_MODES[mode]
        for source_role, observation in observations.items():
            role = {"baseline": "baseline", "first": "first_attempt", "candidate": "reaudit_candidate"}[source_role]
            register("reaudit-static", case, profile, role, observation, "reaudit")

    first_focus = (EVIDENCE / "first-runtime.txt").read_text().splitlines()
    for offset in range(0, len(first_focus), 4):
        name, old, new, _ = first_focus[offset:offset + 4]
        for role, line in (("first_baseline", old), ("first_attempt", new)):
            status, diagnostics = line.strip().split(" ", 1)
            register("first-focused", cases["first/verified-" + name], "file", role,
                     (int(status), literal_eval(diagnostics), ""), "focused")

    for name, role, diagnostics in focused_entries(
        "reaudit", {"baseline": "  baseline ", "reaudit_candidate": "  candidate "}
    ):
        register("reaudit-focused", cases["reaudit/" + name], "file", role,
                 (int(bool(diagnostics)), diagnostics, ""), "focused")

    def observation_key(job, role):
        return (analyzers[role], job.case.id, job.profile.name)

    with ThreadPoolExecutor(max_workers=args.jobs) as pool:
        pending = {}
        for _, job, role, _, _ in requests:
            key = observation_key(job, role)
            if key not in pending:
                pending[key] = pool.submit(invoke_analyzer, job, analyzers[role], args.timeout)

        differences = []
        for audit, job, role, expected, projection in requests:
            result = pending[observation_key(job, role)].result()
            if not equivalent(result, expected, projection):
                differences.append({"audit": audit, "case": job.case.id, "profile": job.profile.name,
                                    "role": role, "expected": expected, "observation": result})

    for audit, count in sorted(counter.items()):
        print(f"{audit}: {count} archived observations")
    print(f"{len(pending)} analyzer invocations, {len(differences)} parity differences")
    for result in differences[:12]:
        print(result["audit"], result["case"], result["profile"], result["role"])
    if args.output:
        args.output.write_text(json.dumps({"schema_version": 1, "counts": counter,
                                          "differences": differences}, indent=2) + "\n")
    return int(bool(differences))


def equivalent(result, expected, projection):
    if result["status"] != "ok" or result["exit"] != expected[0] or result["stderr"] != expected[2]:
        return False
    keys = ["code", "line", "column"]
    if projection != "focused":
        keys += ["endLine", "endColumn", "message"]
    if projection == "reaudit":
        keys += ["file"]
    actual = Counter(tuple(d[k] for k in keys) for d in result["diagnostics"])
    return actual == Counter(map(tuple, expected[1]))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for flag in ("baseline", "first-baseline", "first-attempt", "reaudit-candidate"):
        parser.add_argument(f"--{flag}", required=True)
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--timeout", type=int, default=15)
    parser.add_argument("--output", type=Path)
    raise SystemExit(replay(parser.parse_args()))
