# Agent Development Guidelines

## General Engineering Requirements

- Read the relevant implementation and existing tests before making changes.
- Prefer explicit, strongly typed representations over implicit conventions and loosely structured state.
- Preserve existing public interfaces unless an interface change is explicitly authorized.
- Keep implementation changes focused on the assigned task. Avoid unrelated refactoring.
- Do not introduce behavioral changes during representation-only or structural refactoring unless explicitly authorized.
- Investigate the underlying cause of failures rather than introducing narrowly targeted workarounds.

## Differential Testing

The reusable differential testing framework is located in `test/differential/`.

Read `test/differential/README.md` before modifying analyzer behavior, control-flow construction, variable analysis, or shell semantics.

The differential framework supplements, rather than replaces, ShellCheck's existing test suite.

### Development Workflow

- Rebuild the candidate after modifying implementation sources.
- Use targeted differential comparisons during development to minimize iteration time.
- Reuse cached baseline observations whenever possible.
- Use runtime shell probes to resolve uncertainties about shell semantics.
- Investigate unexpected diagnostic differences, including changes to unrelated diagnostics.
- Do not assume that upstream behavior is necessarily correct.

### Baseline Integrity

- Use the designated immutable upstream baseline executable.
- Never rebuild or replace the baseline using candidate sources.
- Never compare a candidate against itself.
- Preserve shared baseline cache observations unless invalidation is justified.

### Test Integrity

Implementation agents must not modify the differential framework, fixtures, generators, expectations, or verification logic to make a failing implementation pass.

Only an explicitly authorized Spec/Corpus task may modify reviewed diagnostic expectations.

Do not:

- Suppress or exclude failing test cases.
- Weaken assertions or diagnostic expectations.
- Change analysis modes to conceal regressions.
- Modify verification commands to bypass failures.
- Treat an unexpected diagnostic difference as acceptable without justification.

Newly discovered defects should be documented with minimal reproducing inputs and incorporated into the persistent corpus through the designated Spec/Corpus workflow.

## Mandatory Verification Gate

Before declaring an implementation task complete, execute:

```bash
test/differential/verify.sh \
    "$BASELINE" \
    "$GHC" \
    "$STORE_DB" \
    "$BUILD_DB"
```

Resolve these arguments against the designated baseline and the candidate's actual Haskell build environment.

The verification script is the authoritative implementation of the release gate. Do not substitute an incomplete sequence of manually selected checks.

The script must exit successfully.

Verification may be configured using:

- `SC_CACHE_DIR`: Differential observation cache.
- `SC_JOBS`: Maximum parallel differential jobs.
- `SC_REPORT_DIR`: Parent directory for verification artifacts.

Preserve generated verification reports.

## Completion Requirements

Every implementation completion report must include:

- Summary of implementation changes.
- Candidate Git revision and working-tree status.
- Baseline executable identity.
- Verification exit status.
- Unexpected diagnostic differences and their dispositions.
- Verification report directory.
- Known limitations, unresolved failures, and environmental blockers.

If the mandatory verification gate fails or cannot be executed, explicitly report the implementation as unverified.

Passing existing ShellCheck unit tests alone is insufficient to establish semantic correctness.
