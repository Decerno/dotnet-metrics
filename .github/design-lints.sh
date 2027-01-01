#!/usr/bin/env bash
# Run from the repository root with a built analyzer's JSON report.
set -euo pipefail

jq -e --slurpfile config .github/design-lints.json '
  $config[0].linters as $rules
  | [.lints[] | select(.rule as $rule | $rules | has($rule))] as $lints
  | {
      files: .summary.files,
      files_not_analyzed: .summary.files_not_analyzed,
      errors,
      counts: ($rules | map_values(0) | reduce $lints[] as $lint (.; .[$lint.rule] += 1)),
      lints: $lints
    }
' "$1" > "$2"

# Keep paths, diagnostics and other source-derived strings in the artifact.
jq -r '
  "### Design lints (\(.files) files, \(.files_not_analyzed) unreadable)",
  "", "Rule | Findings", "--- | ---:",
  (.counts | to_entries[] | "\(.key) | \(.value)")
' "$2"

jq -e '
  .files > 0 and .files_not_analyzed == 0 and .errors == [] and
  all(.lints[]; .level == "info")
' "$2" > /dev/null
