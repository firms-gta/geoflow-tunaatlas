#!/usr/bin/env bash
# Prints the name (without extension) of an archived run summary, an asset of
# the GitHub release "run-summaries" (see reports.yml).
#
#   find_run_summary.sh REF [EXCLUDE]
#
# REF is either:
#   * the name of a summary, e.g. summary_20261123_324c380;
#   * a branch or tag name, e.g. master or dev: the last summary archived by a
#     complete run of that branch or tag (read from the .json of each summary);
#   * empty: the last summary archived, whatever its branch.
# EXCLUDE: a summary name never returned (the summary of the current run).
#
# Prints nothing if the release or a matching summary does not exist.
# Needs gh (GH_TOKEN) and python3.
set -euo pipefail
REF="${1:-}"
EXCLUDE="${2:-}"
RELEASE="${SUMMARIES_RELEASE:-run-summaries}"

gh release view "$RELEASE" >/dev/null 2>&1 || exit 0

# Names start with the date: sorted, the last is the newest
names=$(gh release view "$RELEASE" --json assets --jq '.assets[].name' \
          | grep -E '^summary_[0-9]{8}_[0-9a-f]{7}\.csv\.gz$' | sed 's/\.csv\.gz$//' \
          | { if [[ -n "$EXCLUDE" ]]; then grep -vx "$EXCLUDE"; else cat; fi; } | sort || true)

if [[ -z "$REF" ]]; then
  echo "$names" | tail -1
  exit 0
fi

if echo "$names" | grep -qx "$REF"; then
  echo "$REF"
  exit 0
fi

# A branch or tag: its newest summary, from the metadata of the summaries
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
gh release download "$RELEASE" --dir "$tmp" --pattern 'summary_*.json' >/dev/null 2>&1 || true
for name in $(echo "$names" | sort -r); do
  [[ -f "$tmp/$name.json" ]] || continue
  branch=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1])).get("branch", ""))' "$tmp/$name.json" 2>/dev/null || true)
  if [[ "$branch" == "$REF" ]]; then
    echo "$name"
    exit 0
  fi
done
