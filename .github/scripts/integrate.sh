#!/usr/bin/env bash
# Shared by the hephaistox projects, copied from auto-build by `bb copy`.
# integrate.sh <pull request>: the last step of « Dependencies » and « Dependabot merge ». Waits for every check of the
# project on the head commit of the pull request, then moves the integration branch, the default one (main, la for an
# application), to that very commit, by a fast-forward: the commit validated is the one that arrives, not validated
# again there (auto-build:REQ-SOC-002, socle:REQ-MAJ-005, socle:REQ-MAJ-006). When the branch moved meanwhile, the
# pull request is rebased and validated again.
# Needs GH_TOKEN, and the permissions contents, pull-requests, actions and statuses in writing, checks in reading.
set -euo pipefail
pr=$1
repo=$GITHUB_REPOSITORY
target=$(gh repo view "$repo" --json defaultBranchRef -q .defaultBranchRef.name)
branch=$(gh pr view "$pr" -R "$repo" --json headRefName -q .headRefName)

has_workflow() { gh api "repos/$repo/contents/.github/workflows/$1.yml?ref=$target" --silent 2> /dev/null; }
checks=()
for w in commit_validation deps_check vulnerabilities audit links; do if has_workflow "$w"; then checks+=("$w"); fi; done

# The last run of the workflow $1 on the commit $2: its conclusion, its status while it runs, empty when it has none.
# GitHub holds what a pull request opened by a workflow triggers, `action_required`: nothing of it ran, so it is no
# result, and the check is started by hand like the others
state() {
  gh api "repos/$repo/actions/workflows/$1.yml/runs?head_sha=$2&per_page=50" \
    -q '[.workflow_runs[] | select(.conclusion != "action_required")] | sort_by(.created_at) | last | if . == null then "" else (.conclusion // .status) end'
}

# How many commits of the integration branch the commit $1 does not have: 0 when the branch did not move
behind() { gh api "repos/$repo/compare/$target...$1" -q .behind_by; }

# Writes, as a status of the commit $1, the result of each check the rule of the integration branch requires. GitHub does
# not count, for that rule, the job of a workflow started by hand, though it succeeded; it counts a status. Only a check
# that succeeded on this very commit gets one. Without a rule, or when it can't be read, nothing is written.
report_required() {
  local required name result conclusion url
  required=$(gh api "repos/$repo/rules/branches/$target" \
    -q '.[] | select(.type == "required_status_checks") | .parameters.required_status_checks[].context' 2> /dev/null) || return 0
  while IFS= read -r name; do
    [ -n "$name" ] || continue
    result=$(CHECK=$name gh api "repos/$repo/commits/$1/check-runs?per_page=100" \
      -q '[.check_runs[] | select(.name == env.CHECK)] | sort_by(.started_at) | last | "\(.conclusion) \(.html_url)"') || result=''
    read -r conclusion url <<< "$result" || true
    if [ "$conclusion" != success ]; then
      echo "::warning::$name, required on $target, has not succeeded on $1"
    elif ! gh api -X POST "repos/$repo/statuses/$1" -f state=success -f context="$name" -f target_url="$url" \
      -f description='Succeeded on this commit, started by hand' --silent; then
      echo "::warning::the result of $name could not be written on $1"
    fi
  done <<< "$required"
}

for _ in 1 2 3; do
  refusal=''
  sha=$(gh api "repos/$repo/git/ref/heads/$branch" -q .object.sha)
  echo "Validation of $sha: ${checks[*]}"
  # A branch pushed by a workflow starts none by itself
  for w in "${checks[@]}"; do
    if [ -z "$(state "$w" "$sha")" ]; then gh workflow run "$w.yml" --ref "$branch" -R "$repo"; fi
  done
  for _ in $(seq 180); do
    sleep 20
    left=''
    for w in "${checks[@]}"; do
      s=$(state "$w" "$sha")
      case "$s" in
        success | skipped | neutral) ;;
        '' | queued | in_progress | waiting | pending | requested) left="$left $w" ;;
        *)
          echo "::error::$w: $s on $sha, the pull request #$pr stays open"; exit 1
          ;;
      esac
    done
    [ -n "$left" ] || break
  done
  [ -z "$left" ] || {
    echo "::error::not over after an hour:$left"; exit 1
  }
  report_required "$sha"
  # Not forced: refused unless it is a fast-forward. Through the API: a git push with this token is refused when a
  # commit changes a workflow, moving the branch is not.
  if [ "$(behind "$sha")" = 0 ] \
    && refusal=$(gh api -X PATCH "repos/$repo/git/refs/heads/$target" -f sha="$sha" -F force=false --silent 2>&1); then
    echo "$target is on $sha"
    gh api -X DELETE "repos/$repo/git/refs/heads/$branch" --silent || true
    # Moved with the token of a workflow, the branch starts none: what follows a commit is started by hand
    for w in documentation docs deploy_prod long_tests; do
      if has_workflow "$w"; then gh workflow run "$w.yml" --ref "$target" -R "$repo"; fi
    done
    exit 0
  fi
  # Refused though the branch did not move: validating again would end the same way
  if [ "$(behind "$sha")" = 0 ]; then
    echo "::error::GitHub refuses to move $target to $sha, validated, the pull request #$pr stays open: ${refusal:-no answer}"
    exit 1
  fi
  echo "$target moved meanwhile: rebased, then validated again"
  gh pr update-branch "$pr" --rebase -R "$repo"
  sleep 10
done
echo "::error::$target moves too often, the pull request #$pr stays open"
exit 1
