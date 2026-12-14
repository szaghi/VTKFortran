#!/usr/bin/env bash
# The project's pipeline on one toolchain, run by .github/workflows/matrix.yml on each toolchain of the fobos
# [scaffold] matrix, with the fortran-toolchains environment contract: FC, CC, CXX, TOOLCHAIN, TOOLCHAIN_OS and
# TOOLCHAIN_FAMILY. Created by fobis scaffold, then the project's. The same script runs locally, in
# `docker run <image>` and in CI.
#
# The families in NONBLOCKING_FAMILIES are evaluated, not enforced (as PENF's, PENF#42): the script always exits 0 for
# them and reports in the job summary ($GITHUB_STEP_SUMMARY) and as ::warning:: annotations. Their known failures are
# listed in scripts/ci/<family>-known-failures.txt (`name  category  note`); against that list a failing test is a
# regression and a passing one is fixed. Any other family exits with the real status of the build and of the tests.
# LFortran is non-blocking until it builds the tests: at 0.69.0-1421-g4c7b34fa2 every program that uses the library
# fails (lfortran/lfortran#19135, the length of a deferred-length character ALLOCATE regenerated from the .mod file, and
# an array constructor of a CLASS(*) character selector, lfortran#20748); behind them see
# scripts/ci/lfortran-known-failures.txt.
set -uo pipefail

NONBLOCKING_FAMILIES="lfortran"

echo "toolchain: $TOOLCHAIN ($TOOLCHAIN_OS, $TOOLCHAIN_FAMILY), FC=$FC"
compiler=$("$FC" --version 2>&1 | head -1)
echo "compiler: $compiler"

nonblocking=''
case " $NONBLOCKING_FAMILIES " in *" $TOOLCHAIN_FAMILY "*) nonblocking=1 ;; esac
summary=${GITHUB_STEP_SUMMARY:-/dev/null}
known_file="scripts/ci/$TOOLCHAIN_FAMILY-known-failures.txt"

# finish <status>: the exit policy
finish() {
  if [[ -n "$nonblocking" ]]; then
    [[ "$1" -eq 0 ]] || echo "non-blocking family $TOOLCHAIN_FAMILY: status $1 reported, exit 0"
    exit 0
  fi
  exit "$1"
}

fobis fetch # the fobos [dependencies]; nothing to do without them

fobis build --mode "tests-$TOOLCHAIN_FAMILY" 2>&1 | tee build.log
build_rc=${PIPESTATUS[0]}
if [[ "$build_rc" -ne 0 ]]; then
  echo "::warning title=$TOOLCHAIN build failed::fobis build --mode tests-$TOOLCHAIN_FAMILY exited $build_rc ($compiler)"
  {
    echo "## $TOOLCHAIN: build failed"
    echo
    echo "\`fobis build --mode tests-$TOOLCHAIN_FAMILY\` exited $build_rc with $compiler. Last lines:"
    echo
    echo '```'
    tail -n 30 build.log
    echo '```'
  } >> "$summary"
  finish "$build_rc"
fi

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
bash scripts/run_tests.sh 2>&1 | tee tests.log
tests_rc=${PIPESTATUS[0]}

# the outcome of each test: "<PASS|FAIL> <name>", colours stripped; XFAIL is a pass and XPASS a failure
sed 's/\x1b\[[0-9;]*m//g' tests.log \
  | awk '$1 ~ /^(PASS|FAIL|XFAIL|XPASS)$/ { print (($1 == "PASS" || $1 == "XFAIL") ? "PASS" : "FAIL"), $2 }' \
  | sort -k2 > "$tmp/outcomes.txt"
total=$(wc -l < "$tmp/outcomes.txt")
passed=$(grep -c '^PASS ' "$tmp/outcomes.txt")
grep '^FAIL ' "$tmp/outcomes.txt" | cut -d' ' -f2 | sort > "$tmp/failed.txt"
grep '^PASS ' "$tmp/outcomes.txt" | cut -d' ' -f2 | sort > "$tmp/passed.txt"

if [[ "$total" -eq 0 ]]; then
  echo "::warning title=$TOOLCHAIN no test parsed::no PASS/FAIL line in the output of scripts/run_tests.sh"
  echo "## $TOOLCHAIN: no test parsed from scripts/run_tests.sh (status $tests_rc)" >> "$summary"
  finish 1
fi

if [[ -f "$known_file" ]]; then
  grep -v -e '^#' -e '^[[:space:]]*$' "$known_file" | awk '{ print $1, $2 }' | sort > "$tmp/known.txt"
else
  : > "$tmp/known.txt"
fi
cut -d' ' -f1 "$tmp/known.txt" | sort > "$tmp/known_names.txt"
regressions=$(comm -23 "$tmp/failed.txt" "$tmp/known_names.txt")
fixed=$(comm -12 "$tmp/passed.txt" "$tmp/known_names.txt")
missing=$(comm -23 "$tmp/known_names.txt" <(cut -d' ' -f2 "$tmp/outcomes.txt" | sort))
known_failing=$(comm -12 "$tmp/failed.txt" "$tmp/known_names.txt" | wc -l)

n_of() { if [[ -z "$1" ]]; then echo 0; else printf '%s\n' "$1" | wc -l; fi; }
n_regressions=$(n_of "$regressions")
n_fixed=$(n_of "$fixed")
n_missing=$(n_of "$missing")

echo
echo "$TOOLCHAIN: $passed/$total passed, $known_failing known failures, $n_regressions regressions, $n_fixed fixed"
for t in $regressions; do
  echo "::warning title=$TOOLCHAIN regression::$t fails and is not in $known_file"
done
for t in $fixed; do
  echo "::warning title=$TOOLCHAIN fixed::$t passes and is listed in $known_file: remove it from the list"
done
for t in $missing; do
  echo "::warning title=$TOOLCHAIN stale entry::$t is listed in $known_file but did not run"
done

# the names are single words: split them on purpose; the backticks are Markdown
# shellcheck disable=SC2016,SC2086
{
  echo "## $TOOLCHAIN: $passed/$total passed"
  echo
  echo "$compiler"
  echo
  echo "| Known failures | Regressions | Fixed | Stale entries |"
  echo "|---|---|---|---|"
  echo "| $known_failing | $n_regressions | $n_fixed | $n_missing |"
  if [[ -s "$tmp/known.txt" ]]; then
    echo
    echo "Known failures still failing, by category (\`$known_file\`):"
    echo
    join -1 1 -2 1 <(comm -12 "$tmp/failed.txt" "$tmp/known_names.txt") "$tmp/known.txt" | awk '{ print $2 }' | sort | uniq -c \
      | awk '{ printf "- %s: %s\n", $2, $1 }'
  fi
  if [[ -n "$regressions" ]]; then
    echo
    echo "**Regressions** (failing, not listed):"
    printf -- '- `%s`\n' $regressions
  fi
  if [[ -n "$fixed" ]]; then
    echo
    echo "**Fixed** (listed, now passing):"
    printf -- '- `%s`\n' $fixed
  fi
} >> "$summary"

finish "$tests_rc"
