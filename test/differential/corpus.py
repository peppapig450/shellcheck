"""Read checked-in cases and reproduce the audit's deterministic matrices."""

from dataclasses import dataclass, replace
from itertools import product
from pathlib import Path, PurePosixPath
from urllib.parse import quote
import json

ROOT = Path(__file__).resolve().parent / "corpus"


@dataclass(frozen=True)
class Profile:
    name: str
    mode: str
    args: tuple[str, ...] = ()
    stdin: bool = False


PROFILES = {
    "stdin": Profile("stdin", "default", stdin=True),
    "file": Profile("file", "default", ("-x",)),
    "full": Profile("full", "full", ("-x", "--extended-analysis=full")),
    "local": Profile("local", "local", ("-x", "--extended-analysis=local")),
    "none": Profile("none", "none", ("-x", "--extended-analysis=false")),
}


@dataclass(frozen=True)
class Case:
    id: str
    entry: str
    source: bytes
    profiles: tuple[str, ...]
    features: tuple[str, ...]
    dialect: str
    diagnostics: tuple[int, ...] = ()
    dependencies: tuple[tuple[str, bytes], ...] = ()
    suites: tuple[str, ...] = ("regression",)
    legacy_name: str | None = None


@dataclass(frozen=True)
class Job:
    case: Case
    profile: Profile

    @property
    def key(self):
        return self.case.id, self.profile.name


def fixture_path(root, name):
    relative = PurePosixPath(name)
    if not relative.parts or relative.is_absolute() or ".." in relative.parts:
        raise ValueError(f"Invalid fixture path: {name}")
    path = root.joinpath(*relative.parts).resolve()
    if not path.is_relative_to(root.resolve()):
        raise ValueError(f"Fixture escapes its directory: {name}")
    return path


def load_cases(root=ROOT):
    catalog = json.loads((root / "cases.json").read_text())
    if catalog["schema_version"] != 1:
        raise ValueError("Unsupported corpus schema")
    cases = []
    for row in catalog["cases"]:
        group, name = row["id"].split("/", 1)
        directory = root / group
        path = fixture_path(directory, row.get("file", name + ".sh"))
        entry = f"prior-{path.name}" if group == "first" else path.name
        dependencies = tuple(
            (name, fixture_path(directory, name).read_bytes())
            for name in row.get("dependencies", [])
        )
        cases.append(Case(
            row["id"], entry, path.read_bytes(), tuple(row["profiles"]),
            tuple(row["features"]), row["dialect"], tuple(row.get("diagnostics", [])),
            dependencies, tuple(row.get("suites", ["regression"])),
        ))
    cases.extend(matrix_cases())
    cases.extend(deep_scope_cases())
    if len({case.id for case in cases}) != len(cases):
        raise ValueError("Duplicate case ID")
    return sorted(cases, key=lambda case: case.id)


def matrix_case(generation, axes, legacy_name, script):
    key = "/".join(quote(value, safe="") for value in axes)
    return Case(
        f"matrix/{generation}/{key}", "input.sh", script.encode(), ("stdin",),
        ("declarations", "nameref", "scope"), "bash",
        suites=("adversarial",), legacy_name=legacy_name,
    )


def matrix_cases():
    declarations = ("local", "declare", "typeset", "builtin local")
    options = ("-n", "+n", "-n +n", "+n -n", "-n --", "-- -n", "-n -n",
               "-n -a", "-n -f", "-n -p", "-n -g", "-a", "-A", "-g", "-I")
    operands = ("out", "out=target", "out+=target", "out=(x y)", "out[0]=target",
                "out=", 'out="${1}"', 'out="["', "'out'", "out[$k]=target", "out=([")
    for command, option, operand in product(declarations, options, operands):
        script = (f"#!/bin/bash\nf() {{\n  out=(one two)\n  {command} {option} {operand}\n"
                  '  printf "%s\\n" "$out"\n}\nf\n')
        yield matrix_case("first", (command, option, operand),
                          f"matrix {command} {option} {operand}", script)

    declarations = ("declare", "local", "typeset", "readonly", "builtin local")
    options = ("-n", "-n +n", "-n -a", "-I", "-g", "+n", "-p", "-f")
    values = ("scalar", "(one two)", '"$items"', '"x y"')
    contexts = {
        "global": "items=(one two)",
        "local": "local items=(one two)",
        "scope": 'if "$1"; then local items=(one two); fi',
        "unset": "unset items",
        "subshell": "( local items=(one two) )",
    }
    for command, option, value, context in product(declarations, options, values, contexts):
        script = (f"#!/bin/bash\nf() {{\n{contexts[context]}\n{command} {option} items={value}\n"
                  'printf "%s\\n" "$items"\n}\nf false\n')
        yield matrix_case("reaudit", (command, option, value, context),
                          f"new matrix {command} {option} {value} {context}", script)


def deep_scope_cases():
    for depth in (8, 32, 64):
        script = (
            "#!/bin/bash\nf() {\n" + "(\n" * depth + "local items=scalar\n" + ")\n" * depth
            + 'items=(one two)\n}\nf\nprintf "%s\\n" "$items"\n'
        )
        yield Case(f"stress/scope-{depth}", "input.sh", script.encode(), ("stdin",),
                   ("scope", "arrays", "subshell"), "bash", (2128,), suites=("adversarial",))


def load_expectations(root=ROOT):
    data = json.loads((root / "expectations.json").read_text())
    if data["schema_version"] != 1:
        raise ValueError("Unsupported expectation schema")
    return data["static"], data["runtime"]


def with_flag(job, option, value):
    """Apply an explicit CLI flag without hiding the original corpus profile."""
    profile = job.profile
    return replace(job, profile=replace(profile, args=profile.args + (f"{option}={value}",)))
