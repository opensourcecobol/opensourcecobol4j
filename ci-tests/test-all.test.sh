#!/bin/bash
#
# Tests of test-all. Most tests run the real script in a small git repository
# with fake tasks (TEST_ALL_TASK_DEFS) that sleep, pass, fail or skip and log
# when they start and end. The --shard tests use the real task definitions
# with -l, which does not run anything.
#
# Linux only (test-all needs flock and GNU timeout).
# Usage: ci-tests/test-all.test.sh   (T_FILTER='l_shard*' to run some tests)

# shellcheck source=ci-tests/lib.sh
. "$(dirname "$0")/lib.sh"

TEST_ALL=$REPO_ROOT/test-all

# Creates $REPO, a git repository with a copy of test-all, and $DEFS
make_repo() {
  REPO=$T_TMP/repo
  mkdir -p "$REPO/tests"
  cp "$TEST_ALL" "$REPO/"
  cp "$REPO_ROOT/tests/embed_db_info.sh" "$REPO/tests/"
  echo original > "$REPO/tracked.txt"
  echo gone > "$REPO/deleted.txt"
  echo ignored.txt > "$REPO/.gitignore"
  git -C "$REPO" init -q
  git -C "$REPO" add -A
  git -C "$REPO" -c user.name=test -c user.email=test@example.invalid \
    -c commit.gpgsign=false commit -q -m init
  export T_MARK=$T_TMP/mark
  mkdir -p "$T_MARK"
  : > "$T_MARK/events"
  WORK=$T_TMP/work
  DEFS=$T_TMP/defs.sh
}

# Writes the task definitions (stdin) after the helpers the fake tasks use
defs() {
  cat > "$DEFS" << 'EOF'
# fake NAME RC SECONDS: logs start/end, prints a line and exits with RC
fake() {
  echo "$(date +%s%N) start $1" >> "$T_MARK/events"
  echo "output of $1"
  sleep "$3"
  echo "$(date +%s%N) end $1" >> "$T_MARK/events"
  return "$2"
}
EOF
  cat >> "$DEFS"
}

# run [ENV=VALUE...] -- ARGS...: runs test-all in $REPO, sets OUT and RC
run() {
  local envs=()
  while [ $# -gt 0 ] && [ "$1" != -- ]; do
    envs+=("$1")
    shift
  done
  shift
  OUT=$(cd "$REPO" && env -u GITHUB_ACTIONS -u TEST_ALL_STRICT -u TEST_ALL_PG_BIN \
    TEST_ALL_DIR="$WORK" TEST_ALL_TASK_DEFS="$DEFS" ${envs[@]+"${envs[@]}"} \
    ./test-all "$@" 2>&1)
  RC=$?
}

# Starts test-all in the background with its own pid in $BG_PID.
# --default-signal=INT: if this suite itself was started with SIGINT ignored
# (as on GitHub Actions), test-all inherits that, and bash cannot trap a
# signal that was ignored on entry. Reset it so the INT trap can be tested.
run_bg() {
  (cd "$REPO" && exec env --default-signal=INT -u GITHUB_ACTIONS TEST_ALL_DIR="$WORK" \
    TEST_ALL_TASK_DEFS="$DEFS" ./test-all "$@" > "$T_TMP/bg.out" 2>&1) &
  BG_PID=$!
}

# wait_for FILE TEXT [SECONDS]
wait_for() {
  local i
  for ((i = 0; i < ${3:-30} * 10; i++)); do
    grep -qF -- "$2" "$1" 2> /dev/null && return 0
    sleep 0.1
  done
  fail "timed out waiting for [$2] in $1"
  return 1
}

# The real task list (-l does not run anything)
real_list() {
  env -u TEST_ALL_TASK_DEFS TEST_ALL_DIR="$T_TMP/work" "$TEST_ALL" -l "$@" 2>&1 | awk '{print $1}'
}

process_running() { pgrep -f -- "^$1\$" > /dev/null; }

# The long sleeps of the fake tasks are "sleep 33.7N". Kill any that a failed
# test left behind (the pattern cannot match this shell's own command line).
kill_leftovers() { pkill -f '^sleep 33\.7[0-9]$' 2> /dev/null; }
trap 'kill_leftovers; rm -rf "$T_ROOT"' EXIT

# ---------------------------------------------------------------------------

l_help() {
  OUT=$("$TEST_ALL" -h 2>&1)
  assert_eq "$?" 0 "exit status"
  assert_contains "$OUT" "--shard K/N"
}

l_unknown_option() {
  make_repo
  defs <<< 'add_task a "" fake a 0 0'
  run -- --bogus
  assert_eq "$RC" 2 "exit status"
  assert_contains "$OUT" "unknown option: --bogus"
}

l_option_without_value() {
  make_repo
  defs <<< 'add_task a "" fake a 0 0'
  run -- -j
  assert_eq "$RC" 2 "exit status"
  assert_contains "$OUT" "-j needs a value"
  run -- -j 0
  assert_eq "$RC" 2 "exit status of -j 0"
  run -- -t x
  assert_eq "$RC" 2 "exit status of -t x"
}

l_list_all_tasks() {
  make_repo
  defs << 'EOF'
add_task a "" fake a 0 0
add_task b "a" fake b 0 0
add_task c "b" fake c 0 0
EOF
  run -- -l
  assert_eq "$RC" 0 "exit status"
  assert_eq "$(awk '{print $1}' <<< "$OUT" | tr '\n' ' ')" "a b c " "tasks"
  assert_contains "$(grep '^c ' <<< "$OUT")" " b" "dependency column"
}

l_pattern_adds_dependencies() {
  make_repo
  defs << 'EOF'
add_task a "" fake a 0 0
add_task b "a" fake b 0 0
add_task c "b" fake c 0 0
add_task d "" fake d 0 0
EOF
  run -- -l c
  assert_eq "$(awk '{print $1}' <<< "$OUT" | tr '\n' ' ')" "a b c " "selected"
}

l_exclude() {
  make_repo
  defs << 'EOF'
add_task a "" fake a 0 0
add_task b "a" fake b 0 0
add_task c "b" fake c 0 0
EOF
  run -- -l -x c
  assert_eq "$(awk '{print $1}' <<< "$OUT" | tr '\n' ' ')" "a b " "selected"
  # A dependency of a selected task is kept even if it matches -x
  run -- -l -x b c
  assert_eq "$(awk '{print $1}' <<< "$OUT" | tr '\n' ' ')" "a b c " "dependency kept"
}

l_no_matching_task() {
  make_repo
  defs <<< 'add_task a "" fake a 0 0'
  # A mistyped pattern must not let a run pass without the tests it meant
  run -- a zzz
  assert_eq "$RC" 2 "exit status"
  assert_contains "$OUT" "no task matches 'zzz'"
  assert_not_contains "$(cat "$T_MARK/events")" "start a" "nothing runs"
  run -- -x a
  assert_eq "$RC" 2 "exit status when everything is excluded"
  assert_contains "$OUT" "no task is selected"
}

l_pattern_excluded_entirely() {
  make_repo
  defs << 'EOF'
add_task a:1 "" fake a1 0 0
add_task a:2 "" fake a2 0 0
add_task b "" fake b 0 0
EOF
  run -- 'a:*' b -x 'a:*'
  assert_eq "$RC" 2 "exit status"
  assert_contains "$OUT" "every task matching 'a:*' is excluded by -x"
  run -- -l 'a:*' -x a:1
  assert_eq "$RC" 0 "exit status when some are left"
}

l_bad_test_java_home() {
  make_repo
  defs <<< 'add_task t "" use_test_java'
  run "TEST_ALL_TEST_JAVA_HOME=$T_TMP/nonexistent" --
  assert_eq "$RC" 1 "exit status"
  assert_contains "$(cat "$WORK/logs/t.log")" "no bin/java in TEST_ALL_TEST_JAVA_HOME"
}

# The patterns of the CI jobs (.github/workflows/test-all.yml) together must
# select every task, so that a new kind of task cannot be left out of CI
l_ci_patterns_cover_all_tasks() {
  local all ci
  all=$(real_list | grep -v '^build:\|^pg:' | sort)
  ci=$( (real_list 'test:sjis:*' 'nist:sjis:*' 'esql:sjis:*' unit:libcobj esql:examples
    real_list 'test:utf8:*' 'nist:utf8:*' 'esql:utf8:*') | grep -v '^build:\|^pg:' | sort -u)
  assert_eq "$ci" "$all" "tasks run by the CI jobs"
  assert_contains "$(cat "$REPO_ROOT/.github/workflows/test-all.yml")" \
    "tasks=('test:sjis:*' 'nist:sjis:*' 'esql:sjis:*' 'unit:libcobj')" "the patterns in the workflow"
  assert_contains "$(cat "$REPO_ROOT/.github/workflows/test-all.yml")" \
    "tasks=('test:utf8:*' 'nist:utf8:*' 'esql:utf8:*')" "the patterns in the workflow"
  assert_contains "$(cat "$REPO_ROOT/.github/workflows/test-all.yml")" \
    "tasks+=('esql:examples')" "the patterns in the workflow"
}

# Every shard of the matrix is there, once: a missing K/N would leave its
# tasks to no job, and the CI would still pass
l_ci_shards_cover_all_tasks() {
  local wf shards n want k
  for wf in pull-request push; do
    shards=$(sed -n 's/^ *shard: *\[\(.*\)\]/\1/p' "$REPO_ROOT/.github/workflows/$wf.yml" | tr -d ' "' | tr , '\n')
    [ -n "$shards" ] || fail "no shards in $wf.yml"
    n=${shards##*/}
    want=$(for ((k = 1; k <= n; k++)); do echo "$k/$n"; done)
    assert_eq "$(sort <<< "$shards")" "$(sort <<< "$want")" "the shards in $wf.yml"
  done
}

# wf_job FILE JOB: the lines of the job JOB of the workflow FILE (in
# .github/workflows/), from its ID to the next job
wf_job() {
  awk -v job="$2" '
    /^jobs:/ { in_jobs = 1; next }
    in_jobs && /^  [A-Za-z0-9_-]+:/ { id = $1; sub(/:$/, "", id) }
    in_jobs && id == job { print }
  ' "$REPO_ROOT/.github/workflows/$1"
}

# wf_jobs FILE: the IDs of the jobs of the workflow FILE, one per line
wf_jobs() {
  awk '
    /^jobs:/ { in_jobs = 1; next }
    in_jobs && /^  [A-Za-z0-9_-]+:/ { id = $1; sub(/:$/, "", id); print id }
  ' "$REPO_ROOT/.github/workflows/$1"
}

# wf_needs FILE JOB: the jobs that JOB needs, one per line (needs: a,
# needs: [a, b], or a list of "- a" lines)
wf_needs() {
  wf_job "$1" "$2" | awk '
    /^    needs:/ {
      v = $0; sub(/^    needs: */, "", v)
      if (v != "") { gsub(/[][ ]/, "", v); n = split(v, a, ","); for (i = 1; i <= n; i++) print a[i]; exit }
      list = 1; next
    }
    list && /^      - / { v = $0; sub(/^      - */, "", v); print v; next }
    list { exit }
  '
}

# assert_needs FILE JOB NEEDED: JOB of FILE needs NEEDED
assert_needs() {
  grep -qx -- "$3" <<< "$(wf_needs "$1" "$2")" ||
    fail "$2 of $1 does not need $3 (needs: $(wf_needs "$1" "$2" | tr '\n' ' '))"
}

# The check that main requires (pr-checks) fails unless every job of
# pull-request.yml passed: it must need them all, or a failing job that it
# does not need would not block the merge
l_ci_pr_checks_needs_every_job() {
  local jobs needs
  jobs=$(wf_jobs pull-request.yml | grep -vx pr-checks | sort)
  needs=$(wf_needs pull-request.yml pr-checks | sort)
  [ -n "$jobs" ] || fail "no jobs in pull-request.yml"
  assert_eq "$needs" "$jobs" "the needs of pr-checks"
}

# pr-checks is required by main: pull-request.yml must run for every pull
# request, also one that changes only Markdown files, or the check never
# reports and the pull request cannot be merged
l_ci_pull_request_runs_for_every_change() {
  local on
  on=$(sed -n '/^on:/,/^[a-z]/p' "$REPO_ROOT/.github/workflows/pull-request.yml")
  assert_contains "$on" "pull_request:" "the triggers of pull-request.yml"
  assert_not_contains "$on" "paths" "the triggers of pull-request.yml"
  assert_not_contains "$on" "branches-ignore" "the triggers of pull-request.yml"
}

# The job gradle-seed (gradle-seed.yml) fills the Gradle cache that the
# test-all jobs read, and gives the dependencies to the Docker build: both
# must run after it, in every workflow that runs them, or they would download
# the dependencies from Maven Central each, which answers 429 then
l_ci_gradle_seed_runs_before_the_gradle_jobs() {
  local wf
  for wf in pull-request.yml push.yml; do
    assert_contains "$(wf_job "$wf" gradle-seed)" "uses: ./.github/workflows/gradle-seed.yml" "gradle-seed of $wf"
    assert_needs "$wf" test-all gradle-seed
  done
  assert_needs pull-request.yml docker-image gradle-seed
  # ... and run when it fails, but not when check-workflows (actionlint) did
  for wf in pull-request.yml push.yml; do
    assert_needs "$wf" test-all check-workflows
    assert_contains "$(wf_job "$wf" test-all)" "!cancelled() && needs.check-workflows.result == 'success'" "test-all of $wf"
  done
  assert_needs pull-request.yml docker-image check-workflows
  assert_contains "$(wf_job pull-request.yml docker-image)" "!cancelled() && needs.check-workflows.result == 'success'" "docker-image of pull-request.yml"
  assert_contains "$(wf_job pull-request.yml docker-image)" "gradle-deps: true" "docker-image of pull-request.yml"
  assert_contains "$(wf_job pull-request.yml gradle-seed)" "upload-artifact: true" "gradle-seed of pull-request.yml"
  # setup-gradle names the cache after the job ID: test-all reads the cache
  # of the job gradle-seed, and only that job saves it
  [ -n "$(wf_job gradle-seed.yml gradle-seed)" ] || fail "gradle-seed.yml has no job gradle-seed"
  assert_contains "$(wf_job gradle-seed.yml gradle-seed)" "cache-read-only: false" "gradle-seed of gradle-seed.yml"
  assert_contains "$(wf_job test-all.yml test)" "GRADLE_BUILD_ACTION_CACHE_KEY_JOB: gradle-seed" "test of test-all.yml"
  assert_contains "$(wf_job test-all.yml test)" "cache-read-only: true" "test of test-all.yml"
}

l_unknown_dependency() {
  make_repo
  defs <<< 'add_task a "nonexistent" fake a 0 0'
  run --
  assert_eq "$RC" 2 "exit status"
  assert_contains "$OUT" "task a depends on an unknown task: nonexistent"
}

l_tasks_that_cannot_run_fail() {
  make_repo
  defs << 'EOF'
add_task a "b" fake a 0 0
add_task b "a" fake b 0 0
add_task c "" fake c 0 0
EOF
  run --
  assert_eq "$RC" 1 "exit status"
  assert_contains "$OUT" "PASS  c"
  assert_contains "$OUT" "did not run"
  assert_contains "$OUT" "pass: 1  fail: 2  skip: 0"
}

l_killed_task_counts_as_failure() {
  make_repo
  defs << 'EOF'
add_task victim "" bash -c 'kill -9 $$'
add_task ok "" fake ok 0 0
EOF
  run --
  assert_eq "$RC" 1 "exit status"
  assert_contains "$OUT" "FAIL  victim"
  assert_contains "$OUT" "PASS  ok"
}

l_all_pass() {
  make_repo
  defs << 'EOF'
add_task a "" fake a 0 0
add_task b "" fake b 0 0
EOF
  run --
  assert_eq "$RC" 0 "exit status"
  assert_contains "$OUT" "PASS  a"
  assert_contains "$OUT" "PASS  b"
  assert_contains "$OUT" "pass: 2  fail: 0  skip: 0"
}

l_pass_fail_skip() {
  make_repo
  defs << 'EOF'
add_task ok "" fake ok 0 0
add_task ns:bad "" fake bad 1 0
add_task sk "" bash -c 'echo "tool not found"; exit 77'
EOF
  run --
  assert_eq "$RC" 1 "exit status"
  assert_contains "$OUT" "pass: 1  fail: 1  skip: 1"
  assert_contains "$OUT" "FAIL  ns:bad"
  assert_contains "$OUT" "$WORK/logs/ns_bad.log"
  assert_contains "$OUT" "SKIP  sk: tool not found" "last line of the log as reason"
  assert_contains "$(cat "$WORK/logs/ns_bad.log")" "output of bad"
}

l_failed_dependency_skips_dependents() {
  make_repo
  defs << 'EOF'
add_task bad "" fake bad 1 0
add_task c "bad" fake c 0 0
add_task d "c" fake d 0 0
add_task e "" fake e 0 0
EOF
  run --
  assert_eq "$RC" 1 "exit status"
  assert_contains "$OUT" "SKIP  c: bad did not pass"
  assert_contains "$OUT" "SKIP  d: c did not pass"
  assert_contains "$OUT" "PASS  e"
  assert_not_contains "$(cat "$T_MARK/events")" "start c" "c must not run"
  assert_not_contains "$(cat "$T_MARK/events")" "start d" "d must not run"
}

l_dependencies_run_first() {
  make_repo
  defs << 'EOF'
add_task a "" fake a 0 1
add_task b "a" fake b 0 0
add_task c "a b" fake c 0 0
EOF
  run --
  assert_eq "$RC" 0 "exit status"
  ended_before "$T_MARK/events" a b || fail "b started before a ended"
  ended_before "$T_MARK/events" b c || fail "c started before b ended"
}

l_strict_counts_skips_as_failures() {
  make_repo
  defs << 'EOF'
add_task ok "" fake ok 0 0
add_task sk "" bash -c 'exit 77'
EOF
  run --
  assert_eq "$RC" 0 "exit status without TEST_ALL_STRICT"
  run TEST_ALL_STRICT=1 --
  assert_eq "$RC" 1 "exit status with TEST_ALL_STRICT=1"
  assert_contains "$OUT" "skipped tasks count as failures"
}

l_parallel_limit() {
  make_repo
  defs << 'EOF'
for n in a b c d e f; do add_task $n "" fake $n 0 1; done
EOF
  run -- -j 2
  assert_eq "$RC" 0 "exit status"
  assert_eq "$(max_concurrency "$T_MARK/events")" 2 "max concurrency with -j 2"
  : > "$T_MARK/events"
  run -- -j 6
  assert_eq "$(max_concurrency "$T_MARK/events")" 6 "max concurrency with -j 6"
  : > "$T_MARK/events"
  run -- -j 1
  assert_eq "$(max_concurrency "$T_MARK/events")" 1 "max concurrency with -j 1"
}

l_timeout() {
  make_repo
  defs << 'EOF'
add_task slow "" fake slow 0 33.71
add_task ok "" fake ok 0 0
EOF
  local start=$SECONDS
  run TEST_ALL_TIMEOUT=2 --
  assert_eq "$RC" 1 "exit status"
  assert_contains "$OUT" "FAIL  slow"
  assert_contains "$OUT" "PASS  ok"
  assert_contains "$(cat "$WORK/logs/slow.log")" "timed out after 2s"
  [ $((SECONDS - start)) -lt 25 ] || fail "took $((SECONDS - start))s"
  sleep 1
  process_running "sleep 33.71" && fail "the timed out task is still running"
  assert_not_contains "$(cat "$T_MARK/events")" "end slow"
}

l_logs_in_github_actions() {
  make_repo
  defs << 'EOF'
add_task bad "" bash -c 'echo "::warning::from the task"; exit 1'
add_task good "" fake good 0 0
EOF
  run GITHUB_ACTIONS=true --
  assert_contains "$OUT" "::group::log of bad"
  assert_contains "$OUT" "::endgroup::"
  assert_contains "$OUT" "::error title=test-all::bad failed"
  assert_contains "$OUT" " ::warning::from the task" "escaped workflow command"
  assert_not_contains "$OUT" $'\n::warning::' "unescaped workflow command"
  assert_not_contains "$OUT" "log of good"
  run --
  assert_not_contains "$OUT" "::group::" "outside GitHub Actions"
}

l_copies_the_work_tree() {
  make_repo
  echo modified > "$REPO/tracked.txt"
  echo new > "$REPO/untracked.txt"
  echo secret > "$REPO/ignored.txt"
  rm "$REPO/deleted.txt"
  defs << 'EOF'
show_tree() {
  local t k
  for k in sjis utf8 unit; do [ -d "$(tree_dir $k)" ] && echo "tree $k"; done
  t=$(tree_dir sjis)
  echo "tracked: $(cat "$t/tracked.txt")"
  ls -a "$t"
  grep '^DB_' "$t/tests/embed_db_info.sh"
}
add_task show "" show_tree
EOF
  run --
  assert_eq "$RC" 0 "exit status"
  local log
  log=$(cat "$WORK/logs/show.log")
  assert_contains "$log" "tree sjis"
  assert_contains "$log" "tree utf8"
  assert_contains "$log" "tree unit"
  assert_contains "$log" "tracked: modified" "uncommitted change"
  assert_contains "$log" "untracked.txt"
  assert_not_contains "$log" "ignored.txt"
  assert_not_contains "$log" "deleted.txt"
  assert_contains "$log" 'DB_NAME=${TEST_ALL_DB_NAME:-testdb}'
  assert_contains "$log" "DB_HOST=localhost"
  assert_not_contains "$log" "DB_PORT=5432" "the private server's port"
  assert_eq "$(cat "$REPO/tests/embed_db_info.sh")" "$(cat "$REPO_ROOT/tests/embed_db_info.sh")" \
    "the original embed_db_info.sh"
}

l_tasks_run_without_locale() {
  make_repo
  defs <<< 'add_task show "" bash -c '\''echo "LANG=[${LANG:-}] LC_ALL=[${LC_ALL:-}] LC_CTYPE=[${LC_CTYPE:-}]"'\'
  run LANG=ja_JP.UTF-8 LC_ALL=C LC_CTYPE=C --
  assert_contains "$(cat "$WORK/logs/show.log")" "LANG=[] LC_ALL=[] LC_CTYPE=[]"
}

l_second_run_is_locked_out() {
  make_repo
  defs <<< 'add_task slow "" fake slow 0 4'
  run_bg
  wait_for "$T_MARK/events" "start slow" || return
  run --
  assert_eq "$RC" 1 "exit status of the second run"
  assert_contains "$OUT" "another test-all is running"
  wait "$BG_PID"
  assert_eq "$?" 0 "exit status of the first run"
}

l_interrupt_stops_tasks() {
  make_repo
  defs <<< 'add_task slow "" fake slow 0 33.72'
  run_bg
  wait_for "$T_MARK/events" "start slow" || return
  kill -INT "$BG_PID"
  wait "$BG_PID"
  assert_eq "$?" 130 "exit status"
  assert_contains "$(cat "$T_TMP/bg.out")" "interrupted"
  sleep 1
  process_running "sleep 33.72" && fail "the task is still running"
}

l_fail_fast_stops_running_tasks() {
  make_repo
  defs << 'EOF2'
add_task slow "" fake slow 0 33.73
add_task bad "" fake bad 1 1
add_task later "slow" fake later 0 0
EOF2
  local t0=$SECONDS
  run -- -f -j 2
  assert_eq "$RC" 1 "exit status"
  [ $((SECONDS - t0)) -lt 20 ] || fail "did not stop early ($((SECONDS - t0))s)"
  assert_contains "$OUT" "STOP  bad failed"
  assert_contains "$(cat "$WORK/logs/slow.log")" "=== stopped by --fail-fast (bad failed)" "mark in the log"
  assert_contains "$OUT" "FAIL  slow" "the stopped task is a failure"
  assert_contains "$OUT" "stopped (--fail-fast)"
  assert_contains "$OUT" "did not run (pending)" "the task not started is a failure"
  assert_contains "$OUT" "pass: 0  fail: 3  skip: 0"
  assert_not_contains "$(cat "$T_MARK/events")" "start later" "later must not run"
  sleep 1
  process_running "sleep 33.73" && fail "the task is still running"
}

# A task that ends in the same round as the failed one keeps its result
l_fail_fast_keeps_tasks_that_ended() {
  make_repo
  defs << 'EOF2'
add_task bad "" fake bad 1 1
add_task good "" fake good 0 1
EOF2
  run -- -f -j 2
  assert_eq "$RC" 1 "exit status"
  assert_contains "$OUT" "PASS  good"
  assert_contains "$OUT" "pass: 1  fail: 1  skip: 0"
}

l_fail_fast_passes_when_all_pass() {
  make_repo
  defs << 'EOF2'
add_task a "" fake a 0 0
add_task b "a" fake b 0 0
add_task sk "" bash -c 'exit 77'
add_task dep "sk" fake dep 0 0
EOF2
  run -- --fail-fast
  assert_eq "$RC" 0 "exit status (a SKIP does not stop the run)"
  assert_contains "$OUT" "pass: 2  fail: 0  skip: 2"
  run TEST_ALL_STRICT=1 -- --fail-fast -j 1
  assert_eq "$RC" 1 "exit status with TEST_ALL_STRICT=1"
  assert_contains "$OUT" "STOP  sk was skipped (TEST_ALL_STRICT=1)"
}

l_longest_tasks_start_first() {
  make_repo
  defs << 'EOF'
add_task esql:x:e "" fake e 0 0
add_task test:x:run "" fake run 0 0
add_task nist:x:SQ "" fake SQ 0 0
EOF
  run -- -j 1
  assert_eq "$(start_order "$T_MARK/events")" "run SQ e" "by the fixed estimates"
}

l_shard_rejects_bad_values() {
  make_repo
  defs <<< 'add_task a "" fake a 0 0'
  local v
  for v in 0/2 3/2 1/0 x 1 1/ /2 -1/2 1/2/3; do
    run -- --shard "$v"
    assert_eq "$RC" 2 "exit status for --shard $v"
  done
  run -- -s 1/1 -l
  assert_eq "$RC" 0 "-s 1/1"
}

l_shard_without_tasks() {
  make_repo
  defs << 'EOF'
add_task a "" fake a 0 0
add_task b "" fake b 0 0
EOF
  run -- --shard 3/3
  assert_eq "$RC" 2 "exit status"
  assert_contains "$OUT" "shard 3/3 has no tasks"
}

l_shard_with_fake_tasks() {
  make_repo
  defs << 'EOF'
add_task build:x "" fake build 0 0
for n in t1 t2 t3 t4 t5; do add_task $n build:x fake $n 0 0; done
EOF
  local one two
  run -- -l --shard 1/2
  one=$(awk '{print $1}' <<< "$OUT" | sort | tr '\n' ' ')
  run -- -l --shard 2/2
  two=$(awk '{print $1}' <<< "$OUT" | sort | tr '\n' ' ')
  assert_contains "$one" "build:x" "shard 1 has the build"
  assert_contains "$two" "build:x" "shard 2 has the build"
  assert_eq "$(echo "$one $two" | tr ' ' '\n' | grep '^t' | sort | tr '\n' ' ')" "t1 t2 t3 t4 t5 " "union"
  run -- --shard 2/2
  assert_eq "$RC" 0 "exit status"
  assert_eq "$(start_order "$T_MARK/events" | tr ' ' '\n' | grep '^t' | sort | tr '\n' ' ')" \
    "$(echo "$two" | tr ' ' '\n' | grep '^t' | sort | tr '\n' ' ')" "the shard runs what -l shows"
}

# Every selected task is in exactly one shard, with its dependencies
check_partition() {
  local n=$1 k all got dup t d
  shift
  all=$(real_list "$@" | grep -v '^build:\|^pg:' | sort)
  got=$(for ((k = 1; k <= n; k++)); do real_list --shard "$k/$n" "$@" | grep -v '^build:\|^pg:'; done | sort)
  dup=$(uniq -d <<< "$got")
  [ -z "$dup" ] || fail "N=$n $*: in more than one shard: $dup"
  assert_eq "$(uniq <<< "$got")" "$all" "N=$n $*: union of the shards"
  for ((k = 1; k <= n; k++)); do
    local listing
    listing=$(env -u TEST_ALL_TASK_DEFS TEST_ALL_DIR="$T_TMP/work" "$TEST_ALL" -l --shard "$k/$n" "$@")
    while read -r t d; do
      for d in $d; do
        grep -q "^$d " <<< "$listing" || fail "N=$n k=$k: $t needs $d, which is missing"
      done
    done <<< "$listing"
  done
}

l_shard_partitions_the_real_tasks() {
  local n
  for n in 1 2 3 4 5; do
    check_partition $n
    check_partition $n 'test:sjis:*' 'nist:sjis:*' 'esql:sjis:*' unit:libcobj esql:examples
    check_partition $n 'test:utf8:*' 'nist:utf8:*' 'esql:utf8:*'
  done
}

# The suites in SPLIT_TESTS are listed as NAME.1 ... NAME.N, not as NAME
l_split_suites_are_listed() {
  assert_eq "$(real_list 'test:*:run*' | grep -v '^build:' | tr '\n' ' ')" \
    "test:sjis:run.1 test:sjis:run.2 test:utf8:run.1 test:utf8:run.2 " "the parts of run"
  assert_contains "$(env -u TEST_ALL_TASK_DEFS TEST_ALL_DIR="$T_TMP/work" "$TEST_ALL" -l 'test:sjis:run' 2>&1)" \
    "no task matches 'test:sjis:run'"
}

# The parts of a split suite run every test once, each in its own directory
# that sees the files of tests/
l_split_suite_runs_every_test_once() {
  make_repo
  mkdir -p "$REPO/tests/fakesuite.src"
  touch "$REPO/tests/fakesuite.src/marker"
  # a stand-in for an autotest suite of 7 tests
  printf '%s\n' '#!/bin/bash' \
    'if [ "$1" = -l ]; then' \
    '  for i in 1 2 3 4 5 6 7; do printf "%4d: f.at:%d    test %d\n" $i $i $i; done' \
    '  exit 0' \
    'fi' \
    '[ "$1" = -C ] || exit 9' \
    'cd "$2" || exit 9' \
    '[ -f fakesuite.src/marker ] || exit 8' \
    'echo "$(basename "$PWD") $4" >> "$T_MARK/ranges"' > "$REPO/tests/fakesuite"
  chmod +x "$REPO/tests/fakesuite"
  git -C "$REPO" add -A
  git -C "$REPO" -c user.name=test -c user.email=test@example.invalid \
    -c commit.gpgsign=false commit -q -m suite
  printf '%s\n' 'for i in 1 2 3; do' \
    '  add_task "s.$i" "" do_autotest sjis fakesuite "$i" 3' \
    'done' | defs
  run --
  assert_eq "$RC" 0 "exit status"
  assert_eq "$(sort "$T_MARK/ranges" | tr '\n' ' ')" \
    "fakesuite.p1 1-2 fakesuite.p2 3-4 fakesuite.p3 5-7 " "the ranges and directories"
  assert_contains "$(cat "$WORK/logs/s.2.log")" "tests 3-4 of 7"
}

l_shard_is_deterministic() {
  local a b
  a=$(real_list --shard 2/3 'test:*' 'nist:*')
  b=$(LC_ALL=C real_list --shard 2/3 'test:*' 'nist:*')
  assert_eq "$b" "$a" "same shard with another locale"
  b=$(real_list --shard 2/3 'nist:*' 'test:*')
  assert_eq "$b" "$a" "same shard with the patterns in another order"
}

l_shard_is_balanced() {
  # LPT: the shards differ by at most the largest single estimate
  local fn n k loads max_task
  fn=$T_TMP/static.sh
  # static_duration reads SPLIT_TESTS for the parts of a split suite
  sed -n -e '/^SPLIT_TESTS=/p' -e '/^static_duration() {/,/^}/p' "$TEST_ALL" > "$fn"
  # shellcheck disable=SC1090
  . "$fn"
  max_task=$(for t in $(real_list 'test:*' 'nist:*' 'esql:*' 'unit:*'); do
    case $t in build:* | pg:*) ;; *) static_duration "$t" ;; esac
  done | sort -n | tail -n 1)
  for n in 2 3 4; do
    loads=$(for ((k = 1; k <= n; k++)); do
      local sum=0 t
      for t in $(real_list --shard "$k/$n" 'test:*' 'nist:*' 'esql:*' 'unit:*'); do
        case $t in build:* | pg:*) ;; *) sum=$((sum + $(static_duration "$t"))) ;; esac
      done
      echo $sum
    done | sort -n)
    [ $(($(tail -n 1 <<< "$loads") - $(head -n 1 <<< "$loads"))) -le "$max_task" ] ||
      fail "N=$n loads $(echo $loads) differ by more than $max_task"
  done
}

l_without_postgresql() {
  make_repo
  defs << 'EOF'
add_task pg:start "" do_pg_start
add_task esql:e1 "pg:start" fake e1 0 0
add_task t1 "" fake t1 0 0
EOF
  run "TEST_ALL_PG_BIN=$T_TMP/nonexistent" --
  assert_eq "$RC" 0 "exit status"
  assert_contains "$OUT" "PostgreSQL (initdb/pg_ctl) not found; the esql:* tasks will be skipped"
  assert_contains "$OUT" "SKIP  pg:start"
  assert_contains "$OUT" "SKIP  esql:e1: pg:start did not pass"
  assert_contains "$OUT" "PASS  t1"
  assert_contains "$OUT" "pass: 1  fail: 0  skip: 2"
  run "TEST_ALL_PG_BIN=$T_TMP/nonexistent" TEST_ALL_STRICT=1 --
  assert_eq "$RC" 1 "exit status with TEST_ALL_STRICT=1"
  run "TEST_ALL_PG_BIN=$T_TMP/nonexistent" -- -x 'esql:*' -x 'pg:*'
  assert_eq "$RC" 0 "exit status without the ESQL tasks"
  assert_not_contains "$OUT" "PostgreSQL (initdb/pg_ctl) not found"
  assert_contains "$OUT" "pass: 1  fail: 0  skip: 0"
}

for t in $(declare -F | awk '{print $3}' | grep '^l_'); do
  run_test "$t"
  kill_leftovers
done
finish
