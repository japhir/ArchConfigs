#!/bin/bash
# PreToolUse on Read|Grep|Bash: ~/org holds private GTD/journal data.
# Metadata (ls, wc, file, grep -c, Glob) is fine; contents only for the files
# listed in org-read-allowlist.txt (paths relative to ~/org, one per line).
# Read/Grep are checked deterministically; Bash is a best-effort guardrail
# (a determined `python -c open(...)` gets through), not a proof.

INPUT=$(cat)
TOOL=$(echo "$INPUT" | jq -r '.tool_name')
ORG="$HOME/org"
ALLOW="$(dirname "$(readlink -f "$0")")/org-read-allowlist.txt"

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
    CMD=$(echo "$INPUT" | jq -r '.tool_input.command // empty')
    CWD=$(echo "$INPUT" | jq -r '.cwd // empty')
    # Strip allowlisted paths, then look for any remaining mention of ~/org.
    REST="$CMD"
    if [ -f "$ALLOW" ]; then
      while IFS= read -r rel; do
        [ -z "$rel" ] && continue
        for pre in "$ORG" '~/org' '$HOME/org'; do REST=${REST//"$pre/$rel"/}; done
      done < "$ALLOW"
    fi
    MENTIONS=0
    # ~/org as a whole path component: ~/org-boxes and ~/org.bak are siblings.
    printf '%s' "$REST" | grep -qE "(~|\\\$HOME|$HOME)/org(/|[^A-Za-z0-9._-]|$)" && MENTIONS=1
    under_org "$(canon "${CWD:-/}")" && MENTIONS=1
    [ "$MENTIONS" = 1 ] || exit 0
    # Counting greps only print numbers.
    READERS=$(printf '%s' "$REST" | sed -E 's/grep +-[a-zA-Z]*c[a-zA-Z]*//g')
    if printf '%s' "$READERS" | grep -qE '(^|[^a-zA-Z_-])(cat|head|tail|less|more|bat|sed|awk|rg|grep|emacs|emacsclient|python3?|perl|jq|strings|xxd|od|cp|rsync|tar|zip|base64|git|diff|sort|uniq|cut|tr)([^a-zA-Z_-]|$)'; then
      # The match is on the text, so a mention is refused like a read.
      deny "Bash command reads inside ~/org, or names it beside a reader word. If it only mentions the folder (a note, a commit message), write 'the org folder' instead of the path and run it again."
    fi
    ;;
esac
exit 0
