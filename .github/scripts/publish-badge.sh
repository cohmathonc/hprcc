#!/usr/bin/env bash
# Commit the coverage badge files to the orphan `badges` branch.
#
#   publish-badge.sh <dir holding coverage.json and coverage.svg>
#
# Environment:
#   REMOTE_URL     git remote to push to (CI: the repo, authenticated with the
#                  job's GITHUB_TOKEN; no PAT, gist or secret)
#   SOURCE_SHA     the commit the badge measures
#   SOURCE_BRANCH  the default branch SOURCE_SHA is on
#   BADGE_BRANCH   optional, default `badges`
#
# Two runs can race on the branch. The workflow's concurrency group serialises
# the job, and this script also:
#   - never force-pushes: a rejected push refetches and retries, so a stale
#     checkout can only fail, never overwrite;
#   - refuses to go backwards: each commit records `Source-Commit: <sha>`, and
#     a run whose SOURCE_SHA is an ancestor of the recorded one leaves the
#     badge alone (an older run finishing after a newer one).
# The same file is kept in hprcc and haemProcessR; change both.
set -euo pipefail

src=$(cd "${1:?usage: publish-badge.sh <badge-dir>}" && pwd)
: "${REMOTE_URL:?}" "${SOURCE_SHA:?}" "${SOURCE_BRANCH:?}"
branch=${BADGE_BRANCH:-badges}
files=(coverage.json coverage.svg)
for f in "${files[@]}"; do
  [ -f "$src/$f" ] || { echo "missing $src/$f" >&2; exit 1; }
done

scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT

# Called as `if publish_once`, where bash ignores `set -e`: every step that
# matters returns explicitly.
publish_once() {
  local work
  work=$(mktemp -d "$scratch/attempt.XXXX") || return 1
  git -C "$work" init -q || return 1
  git -C "$work" remote add origin "$REMOTE_URL" || return 1
  git -C "$work" config user.name "github-actions[bot]"
  git -C "$work" config user.email "41898282+github-actions[bot]@users.noreply.github.com"

  if git -C "$work" fetch -q origin "refs/heads/$branch"; then
    git -C "$work" checkout -q -B "$branch" FETCH_HEAD || return 1
    local prev
    prev=$(git -C "$work" log -1 --format=%B | sed -n 's/^Source-Commit: //p' | tail -n 1)
    if [ -n "$prev" ] && [ "$prev" != "$SOURCE_SHA" ]; then
      # Commits only (no trees or blobs): enough for the ancestry test.
      git -C "$work" fetch -q --filter=tree:0 origin "refs/heads/$SOURCE_BRANCH" 2>/dev/null ||
        git -C "$work" fetch -q origin "refs/heads/$SOURCE_BRANCH"
      if git -C "$work" merge-base --is-ancestor "$SOURCE_SHA" "$prev" 2>/dev/null; then
        echo "The badge already measures $prev, which is newer than $SOURCE_SHA; leaving it."
        return 0
      fi
    fi
  else
    echo "No $branch branch yet; creating it as an orphan."
    git -C "$work" checkout -q --orphan "$branch" || return 1
  fi

  cp "${files[@]/#/$src/}" "$work/" || return 1
  git -C "$work" add "${files[@]}" || return 1
  local value
  value=$(sed -n 's/.*"message":"\([^"]*\)".*/\1/p' "$src/coverage.json")
  # --allow-empty: an unchanged figure still records which commit it measures,
  # which the ancestry check above relies on.
  git -C "$work" commit -q --allow-empty \
    -m "coverage ${value} at ${SOURCE_SHA:0:7}" \
    -m "Source-Commit: $SOURCE_SHA" || return 1
  git -C "$work" push -q origin "HEAD:refs/heads/$branch" || return 1
  echo "Published coverage ${value} for ${SOURCE_SHA:0:7} to $branch."
}

for attempt in 1 2 3 4 5; do
  if publish_once; then exit 0; fi
  echo "Push to $branch failed (attempt $attempt); refetching and retrying." >&2
  sleep $((attempt * 3))
done
echo "Could not publish the badge after 5 attempts." >&2
exit 1
