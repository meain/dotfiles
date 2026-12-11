#!/usr/bin/env bash
set -e

# The team uses a kanban board, not sprints. List the current user's open
# tickets that are still in "To Do" across the DP and VMCP projects.
# Prints one JSON array: [{ "key", "status", "summary" }, ...]
# (empty array when nothing is in To Do).

me=$(jira me)

for project in DP VMCP; do
    jira issue list -p "$project" -a"$me" -s"To Do" --plain --no-headers --no-truncate \
        --columns key,status,summary --delimiter '|' 2>/dev/null || true
done | jq -R -s '
    split("\n")
    | map(select(length > 0) | split("|") | {
        key: .[0],
        status: .[1],
        summary: (.[2:] | join("|"))
      })'
