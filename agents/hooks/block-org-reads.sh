#!/bin/bash
# PreToolUse on Read|Grep|Bash: ~/org holds private GTD/journal data.
# Metadata (ls, wc, file, grep -c, Glob) is fine; contents only for the files
# listed in org-read-allowlist.txt (paths relative to ~/org, one per line).
# Read/Grep are checked deterministically. Bash is a best-effort guardrail, not
# a proof: org-bash-reads.py splits the line into its commands and refuses one
# that is given a path in the folder, or text that names it, unless it is known
# to print none of the contents (a commit message, a note, a search pattern).
# What still gets through: a line that never names the folder, such as a script
# that reads it, code that puts the path together from parts, a variable set
# before the line, or a search from a folder above it; a reader the list there
# lacks (tac, nl, vim, file -f); and a file copied or linked out by an earlier command.

INPUT=$(cat)
TOOL=$(echo "$INPUT" | jq -r '.tool_name')
ORG="$HOME/org"
HERE="$(dirname "$(readlink -f "$0")")"
ALLOW="$HERE/org-read-allowlist.txt"

deny() {
  jq -n --arg why "$1" '{hookSpecificOutput:{hookEventName:"PreToolUse",permissionDecision:"deny",
    permissionDecisionReason:($why + " ~/org is private: metadata only (ls, wc, file, grep -c). Contents are allowed only for the files in agents/hooks/org-read-allowlist.txt; ask the user to extend it rather than working around this.")}}'
  exit 0
}

allowed() {  # $1: absolute path
  [ -f "$ALLOW" ] || return 1
  while IFS= read -r rel; do
    [ -n "$rel" ] && [ "$1" = "$ORG/$rel" ] && return 0
  done < "$ALLOW"
  return 1
}

under_org() { case "$1" in "$ORG"|"$ORG"/*) return 0 ;; esac; return 1; }

# Canonical path, existing or not (GNU `realpath -m`; BSD realpath lacks -m).
# Falls back to the raw path so a missing tool never empties it (fail-open).
canon() { local c; c=$(python3 -Ic 'import os,sys; print(os.path.realpath(sys.argv[1]))' "$1" 2>/dev/null); printf '%s' "${c:-$1}"; }

case "$TOOL" in
  Read)
    F=$(echo "$INPUT" | jq -r '.tool_input.file_path // empty')
    F=$(canon "$F")
    under_org "$F" && ! allowed "$F" && deny "Read of $F blocked."
    ;;
  Grep)
    P=$(echo "$INPUT" | jq -r '.tool_input.path // empty')
    [ -z "$P" ] && P=$(echo "$INPUT" | jq -r '.cwd')
    P=$(canon "$P")
    MODE=$(echo "$INPUT" | jq -r '.tool_input.output_mode // "files_with_matches"')
    [ "$MODE" = "content" ] || exit 0
    # A search rooted above ~/org would sweep it too.
    case "$ORG/" in "$P"/*) deny "Content grep over $P would include ~/org." ;; esac
    under_org "$P" && ! allowed "$P" && deny "Content grep in $P blocked."
    ;;
  Bash)
    VERDICT=$(printf '%s' "$INPUT" | python3 -I "$HERE/org-bash-reads.py" "$ORG" "$ALLOW" 2>/dev/null)
    case "$VERDICT" in
      allow) ;;
      'deny '*) deny "Bash command blocked: ${VERDICT#deny }" ;;
      *) # No answer (no python3, a crash): refuse whatever may name the folder.
        case "$(echo "$INPUT" | jq -r '.tool_input.command, .cwd')" in
          *org*) deny "Bash command blocked: org-bash-reads.py gave no answer." ;;
        esac ;;
    esac
    ;;
esac
exit 0
