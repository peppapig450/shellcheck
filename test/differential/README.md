# ShellCheck differential tests

Compare prebuilt ShellCheck executables against a checked-in corpus. Use Python 3.11 or newer. Build the analyzers separately with the same compiler and settings for source comparisons. The runner leaves the executables and their worktrees untouched.

## Select and run cases

```sh
python3 test/differential list --suite smoke
python3 test/differential list --feature scope --diagnostic SC2128 --mode default --json

BASELINE=/path/to/baseline/shellcheck
CANDIDATE=/path/to/candidate/shellcheck

python3 test/differential compare --baseline "$BASELINE" --candidate "$CANDIDATE" \
  --feature scope --mode default --jobs 4 --output /tmp/shellcheck-scope.json

python3 test/differential compare --baseline "$BASELINE" --candidate "$CANDIDATE" \
  --suite all --jobs 8 --output /tmp/shellcheck-all.json

python3 test/differential compare --baseline "$BASELINE" --candidate "$CANDIDATE" \
  --rerun-from /tmp/shellcheck-all.json --suite all --output /tmp/shellcheck-rerun.json

python3 test/differential verify --candidate "$CANDIDATE" \
  --case 'reaudit/same-command-*' --mode default

python3 test/differential compare --baseline "$BASELINE" --candidate "$CANDIDATE" \
  --tracked . --output /tmp/shellcheck-tracked.json
```

Use `--case` for shell-style patterns, `--feature` for semantic groups, and `--dialect`, `--diagnostic`, `--profile`, or `--mode` to narrow the run. Repeated values of one selector are alternatives. Different selectors combine. `regression` is the default suite. `smoke` selects a small set of fixtures, `adversarial` selects generated and malformed cases, and `all` includes every pair. When you pass `--tracked`, the runner analyzes the selected worktree’s tracked shell files as stdin, separate from the packaged corpus.

The `stdin` and `file` profiles use the executable’s default analysis setting. File profiles allow the companion sources declared by the fixture. Use `--mode full`, `--mode local`, or `--mode none` to select explicit analysis settings. `none` uses the historical `--extended-analysis=false` spelling to reproduce the audits. `--shell` and repeatable `--enable` flags can override the static invocation. Overridden comparisons still report diagnostic deltas. Reviewed assertions apply to the original profiles. Both executables need to support the selected flags and `json1`.

The JSON report contains both normalized observations, diagnostic additions and removals, reviewed findings, unresolved deltas, and process failures. Severity, spans, messages, repeated findings, and fix replacements participate in comparison. A move appears as a removal at the old position and an addition at the new position. `verify` reports how many pairs had reviewed assertions. In `compare`, an identical known-incorrect result on both sides is recorded as an upstream defect. The exit codes are 0 for a complete run without a blocking finding, 1 for a regression or failed assertion, and 2 for infrastructure or analyzer failures. Use `--fail-on unresolved` when an unclassified diagnostic delta should also block.

Baseline observations are cached in `~/.cache/shellcheck-differential` by default. Use `--cache-dir /tmp/sc-cache` for an isolated cache and `--no-cache` for an uncached run. The key includes the baseline executable’s SHA-256, input and companion file contents, active profile and flags, and deadline. Changing the candidate can reuse baseline observations. Candidate runs and failed baseline executions are uncached. Keep companion files inside the fixture tree so the cache can identify them. The report’s baseline `seconds` field records the original analyzer process duration on cache hits.

## Runtime and API probes

```sh
python3 test/differential runtime --feature scope \
  --shell bash=/path/to/bash --shell ksh=/path/to/ksh \
  --output /tmp/shellcheck-runtime.json

python3 test/differential api --ghc /path/to/ghc \
  --package-db /path/to/cabal/store/package.db \
  --package-db /path/to/build/packagedb/ghc-VERSION \
  --output /tmp/shellcheck-api.json
```

`runtime` executes only cataloged shell probes. Interpreter paths and versions are recorded. An unavailable default interpreter is reported as a skip. Use Bash 5.3 and ksh93 to reproduce the audited runtime results. Static commands do not execute source fixtures. The API probes compile and run the positional and record-style clients against a Cabal package database you supply. Use `--probe` to select one. `--expect incompatible` checks for the documented re-audit failure signatures. The default checks compatibility.

## Add a regression case

1. Put the smallest shell reproducer and any companion files in the corpus. Add a row to [cases.json](corpus/cases.json) with a stable ID, dialect, semantic tags, diagnostic IDs, profiles, and companion paths. The first-audit file profile retains the historical `prior-` entry names so archived filenames still match.
2. Add a reviewed rule to [expectations.json](corpus/expectations.json) with the applicable modes, whether the diagnostic should be present, and the reason. A diagnostic selector is `[code]`, `[code, line]`, or `[code, line, column]`, on the main fixture. Keep shared upstream defects visible by stating the intended expectation. Exploratory cases can omit rules, in which case their changes remain unresolved.
3. When shell behavior establishes the expectation, add its expected exit and stdout to the runtime map. Use `postlude` for an inspection command that should not appear in the static fixture. Then run the paired static comparison and the runtime probe.

Generated cases have deterministic IDs and do not execute as shell scripts. The two declaration matrices are in [corpus.py](corpus.py). The imported fixtures include runtime controls, source-boundary cases, malformed inputs, and the archived Haskell clients.

## Replay the audits

The [evidence directory](corpus/evidence) contains the original static audit JSON, the focused transcripts, and hashes of the original matrix inputs. Use the same reference executables to verify migration parity. This command compares the fields the original runners recorded, including diagnostic multiplicity, exit status, and location. The consolidated runner also records severity and fix data on fresh runs.

```sh
python3 test/differential/verify_archives.py \
  --first-baseline /path/to/first-audit-upstream/shellcheck \
  --first-attempt /path/to/first-attempt/shellcheck \
  --baseline /path/to/re-audit-upstream/shellcheck \
  --reaudit-candidate /path/to/re-audit-candidate/shellcheck \
  --jobs 8 --output /tmp/shellcheck-parity.json

python3 -m unittest discover -s test/differential -v
```

The audited upstream baseline was `434aefb`. The first-attempt snapshot is `1cde2db`. The re-audit candidate included uncommitted changes at `434aefb`, so a build of that commit alone cannot replay its observations.
