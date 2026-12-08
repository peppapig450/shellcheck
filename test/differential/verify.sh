

#!/usr/bin/env bash

set -euo pipefail

declare BASELINE GHC STORE_DB BUILD_DB
declare REPO_ROOT CANDIDATE REPORT_DIR CACHE_DIR

readonly JOBS=${SC_JOBS:-8}

declare -a PASSED=()
declare -a FAILED=()

usage() {
    cat <<'EOF'
Usage: verify.sh BASELINE GHC STORE_DB BUILD_DB

Environment:
    SC_CACHE_DIR   Cache directory (default: /tmp/sc-cache)
    SC_JOBS        Parallel jobs (default: 8)
    SC_REPORT_DIR  Parent directory for verification reports
EOF
}

die() {
    printf 'error: %s\n' "$*" >&2
    exit 1
}

section() {
    printf '\n=== %s ===\n' "$1"
}

absolute_path() {
    perl -MFile::Spec -e '
        print File::Spec->rel2abs($ARGV[0]), "\n";
    ' -- "$1"
}

require_executable() {
    [[ -f $1 && -x $1 ]] ||
        die "Invalid executable: $1"
}

require_directory() {
    [[ -d $1 ]] ||
        die "Invalid directory: $1"
}

require_dependencies() {
    local cmd

    for cmd in git cabal python3 perl tee mktemp; do
        command -v "$cmd" >/dev/null ||
            die "Required command not found: $cmd"
    done

    perl -MDigest::SHA -MJSON::PP -MFile::Spec -e 1 ||
        die "Required Perl modules unavailable"
}

parse_args() {
    case ${1-} in
        -h|--help)
            usage
            exit 0
            ;;
    esac

    if (( $# != 4 )); then
        usage >&2
        exit 2
    fi

    require_dependencies

    BASELINE=$(absolute_path "$1")
    GHC=$(absolute_path "$2")
    STORE_DB=$(absolute_path "$3")
    BUILD_DB=$(absolute_path "$4")
    CACHE_DIR=$(absolute_path "${SC_CACHE_DIR:-/tmp/sc-cache}")

    readonly BASELINE GHC STORE_DB BUILD_DB CACHE_DIR
}

validate_environment() {
    require_executable "$BASELINE"
    require_executable "$GHC"

    [[ $JOBS =~ ^[1-9][0-9]*$ ]] ||
        die "Invalid job count: $JOBS"
}

initialize() {
    local report_parent

    REPO_ROOT=$(git -C "$(dirname -- "${BASH_SOURCE[0]}")" \
        rev-parse --show-toplevel)

    report_parent=$(absolute_path "${SC_REPORT_DIR:-/tmp}")

    mkdir -p -- "$CACHE_DIR" "$report_parent"

    REPORT_DIR=$(mktemp -d "$report_parent/sc-verify.XXXXXXXX")

    readonly REPO_ROOT REPORT_DIR

    cd -- "$REPO_ROOT"
}

record_source_state() {
    git rev-parse HEAD > "$REPORT_DIR/revision.txt"
    git status --porcelain > "$REPORT_DIR/git-status.txt"
    git diff HEAD --binary > "$REPORT_DIR/candidate.patch"
}

record_binary_state() {
    perl -MDigest::SHA -MJSON::PP -e '
        use strict;
        use warnings;

        sub describe {
            my ($path) = @_;

            return {
                path   => $path,
                sha256 => Digest::SHA->new(256)
                    ->addfile($path, "b")
                    ->hexdigest,
            };
        }

        print JSON::PP->new->canonical->pretty->encode({
            baseline  => describe($ARGV[0]),
            candidate => describe($ARGV[1]),
        });
    ' -- "$BASELINE" "$CANDIDATE" \
        > "$REPORT_DIR/binaries.json"
}

print_configuration() {
    printf '%-14s %s\n' \
        "Repository:" "$REPO_ROOT" \
        "Revision:"   "$(git rev-parse HEAD)" \
        "Baseline:"   "$BASELINE" \
        "Cache:"      "$CACHE_DIR" \
        "Reports:"    "$REPORT_DIR" \
        "Jobs:"       "$JOBS"
}

build_candidate() {
    section "Build candidate"

    cabal build exe:shellcheck lib:ShellCheck \
        2>&1 | tee "$REPORT_DIR/build.log"

    CANDIDATE=$(cabal list-bin exe:shellcheck)
    CANDIDATE=$(absolute_path "$CANDIDATE")

    readonly CANDIDATE

    require_executable "$CANDIDATE"
    require_directory "$STORE_DB"
    require_directory "$BUILD_DB"

    [[ ! $BASELINE -ef $CANDIDATE ]] ||
        die "Baseline and candidate reference the same file"

    printf 'Candidate: %s\n' "$CANDIDATE"
}

run_check() {
    local name=$1 status
    shift

    section "$name"

    if "$@" 2>&1 | tee "$REPORT_DIR/$name.log"; then
        PASSED+=("$name")
        printf 'PASS: %s\n' "$name"
    else
        status=$?
        FAILED+=("$name (exit $status)")
        printf 'FAIL: %s (exit %d)\n' "$name" "$status" >&2
    fi
}

differential_compare() {
    python3 test/differential compare \
        --baseline "$BASELINE" \
        --candidate "$CANDIDATE" \
        --fail-on unresolved \
        --cache-dir "$CACHE_DIR" \
        --jobs "$JOBS" \
        "$@"
}

verify_api() {
    python3 test/differential api \
        --ghc "$GHC" \
        --package-db "$STORE_DB" \
        --package-db "$BUILD_DB" \
        --output "$REPORT_DIR/sc-api.json"
}

verify_candidate() {
    run_check cabal-test \
        cabal test

    run_check framework-test \
        python3 -m unittest discover -s test/differential -v

    run_check differential-corpus \
        differential_compare \
            --suite all \
            --output "$REPORT_DIR/sc-diff.json"

    run_check differential-tracked \
        differential_compare \
            --tracked . \
            --output "$REPORT_DIR/sc-tracked.json"

    run_check api-compatibility \
        verify_api
}

print_summary() {
    local name

    section "Verification summary"

    printf 'Passed: %d\n' "${#PASSED[@]}"
    printf 'Failed: %d\n' "${#FAILED[@]}"

    for name in "${PASSED[@]}"; do
        printf '  PASS  %s\n' "$name"
    done

    for name in "${FAILED[@]}"; do
        printf '  FAIL  %s\n' "$name"
    done

    printf '\nReports: %s\n' "$REPORT_DIR"
}

main() {
    parse_args "$@"
    validate_environment
    initialize

    print_configuration
    record_source_state

    build_candidate
    record_binary_state

    verify_candidate
    print_summary | tee "$REPORT_DIR/summary.txt"

    (( ${#FAILED[@]} == 0 ))
}

main "$@"
