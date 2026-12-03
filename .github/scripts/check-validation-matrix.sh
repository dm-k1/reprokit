#!/usr/bin/env bash
# Fails when the validation workflow's matrices and the validation scripts disagree: every group
# of min_checked_share in check-false-positives.R and every section of check-planted-errors.R
# must be in a matrix of .github/workflows/validation.yaml, and every matrix entry must exist.
# Matrix lines read: `types: "a,b"` (false positives) and `sections: [a, b]` (planted errors).
set -euo pipefail
wf=.github/workflows/validation.yaml
fp=inst/validation/check-false-positives.R
pe=inst/validation/check-planted-errors.R

script_groups=$(awk '/^min_checked_share <- c\(/ {on=1; next} on && /^[^ ]/ {on=0}
  on && match($0, /^ +[A-Za-z0-9_]+ =/) {s=substr($0, RSTART, RLENGTH); gsub(/[ =]/, "", s); print s}' "$fp" | sort -u)
script_sections=$(grep -E '^section_names <- c\(' "$pe" | grep -oE '"[A-Za-z0-9_]+"' | tr -d '"' | sort -u)
matrix_groups=$(grep -E 'types: "' "$wf" | sed -E 's/.*types: "([^"]*)".*/\1/' | tr ',' '\n' | sort -u)
matrix_sections=$(grep -E '^ +sections: \[' "$wf" | sed -E 's/.*\[(.*)\].*/\1/' | tr ',' '\n' | tr -d ' ' | sort -u)

for v in script_groups script_sections matrix_groups matrix_sections; do
  [ -n "${!v}" ] || { echo "::error::could not extract $v"; exit 1; }
done

status=0
report() { # label, only-in-first, explanation
  if [ -n "$2" ]; then
    echo "::error::$1: $(echo $2 | tr '\n' ' ')"
    status=1
  fi
}
report "false-positive groups missing from the workflow matrix" "$(comm -23 <(echo "$script_groups") <(echo "$matrix_groups"))"
report "workflow matrix groups that are not in min_checked_share" "$(comm -13 <(echo "$script_groups") <(echo "$matrix_groups"))"
report "planted-error sections missing from the workflow matrix" "$(comm -23 <(echo "$script_sections") <(echo "$matrix_sections"))"
report "workflow matrix sections that are not in section_names" "$(comm -13 <(echo "$script_sections") <(echo "$matrix_sections"))"
[ "$status" -eq 0 ] && echo "validation matrices match the scripts: $(echo "$script_groups" | wc -l | tr -d ' ') groups, $(echo "$script_sections" | wc -l | tr -d ' ') sections"
exit "$status"
