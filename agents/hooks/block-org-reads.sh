#!/bin/bash
# PreToolUse on Read|Grep|Bash: ~/org holds private GTD/journal data.
# Metadata (ls, wc, file, grep -c, Glob) is fine; contents only for the files
# listed in org-read-allowlist.txt (paths relative to ~/org, one per line).
# The other way in is an open session: the user starts claude with ORG_OPEN=1
# (agents/open-session.md), and then the files on his open list ~/org/.agent-open
# are readable too: same form, and a line ending in / opens a folder. The
# household folder is never opened that way.
# Read/Grep are checked deterministically; Bash is a best-effort guardrail
# (a determined `python -c open(...)` gets through), not a proof.

INPUT=$(cat)
TOOL=$(echo "$INPUT" | jq -r '.tool_name')
ORG="$HOME/org"
ALLOW="$(dirname "$(readlink -f "$0")")/org-read-allowlist.txt"

deny() {
  jq -n --arg why "$1" '{hookSpecificOutput:{hookEventName:"PreToolUse",permissionDecision:"deny",
    permissionDecisionReason:($why + " ~/org is private: metadata only (ls, wc, file, grep -c). Contents are allowed only for the files in agents/hooks/org-read-allowlist.txt and, in an open session (one the user started with ORG_OPEN=1), the files on his open list ~/org/.agent-open, by Read, Grep or a plain cat/head/tail/grep. Only the user extends a list or starts an open session: ask, rather than working around this.")}}'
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

# Was the nearest claude above this hook started with ORG_OPEN=1? The hook's own
# environment cannot tell: an "env" entry written to a settings file mid-session
# reaches it. /proc keeps what a process was started with; without /proc, closed.
open_session() {
  local p=$PPID
  while [ "${p:-0}" -gt 1 ] && [ -r "/proc/$p/environ" ]; do
    if [ "$(cat "/proc/$p/comm")" = claude ]; then
      tr '\0' '\n' < "/proc/$p/environ" | grep -qx 'ORG_OPEN=1'; return
    fi
    p=$(sed -n 's/^PPid:[[:space:]]*//p' "/proc/$p/status")
  done
  return 1
}

opened() {  # $1: canonical path; is it on the open list, in an open session?
  local rel
  case "$1/" in "$ORG"/iljline/*) return 1 ;; esac
  under_org "$1" && [ -f "$ORG/.agent-open" ] && open_session || return 1
  # A search of a folder could follow a symlink out of it.
  [ -d "$1" ] && [ -n "$(find "$1" -type l -print -quit)" ] && return 1
  while IFS= read -r rel || [ -n "$rel" ]; do
    case "$rel" in
      '') ;;
      */) case "$1/" in "$ORG/$rel"*) return 0 ;; esac ;;
      *) [ "$1" = "$ORG/$rel" ] && [ ! -d "$1" ] && return 0 ;;
    esac
  done < "$ORG/.agent-open"
  return 1
}

# Is the command only plain readers in a pipe (nothing that writes, substitutes
# or runs a second command), with every ~/org path in it readable?
opened_cmd() {  # $1: command
  local c t f arg cmd
  c=${1//'$HOME'/\~}; c=${c//"$HOME"/\~}
  arg="([^|;&<>\`\$()'\"\\\\[:cntrl:]]|'[^'[:cntrl:]]*'|\"[^\"\`\$\\\\[:cntrl:]]*\")*"
  cmd=" *(cat|head|tail|grep|wc|cut|nl) $arg"
  open_session && [[ $c =~ ^$cmd(\|$cmd)*$ ]] || return 1
  while IFS= read -r t; do
    t=${t%[\"\']}  # a quote that ends the path; any other could hide a climb
    case "$t" in *[*?{[\"\']*) return 1 ;; esac
    f=$(canon "$HOME${t#\~}")
    allowed "$f" || opened "$f" || return 1
  done < <(printf '%s\n' "$c" | grep -oE '~/org[^ |]*')
}

case "$TOOL" in
  Read)
    F=$(echo "$INPUT" | jq -r '.tool_input.file_path // empty')
    F=$(canon "$F")
    under_org "$F" && ! allowed "$F" && ! opened "$F" && deny "Read of $F blocked."
    ;;
  Grep)
    P=$(echo "$INPUT" | jq -r '.tool_input.path // empty')
    [ -z "$P" ] && P=$(echo "$INPUT" | jq -r '.cwd')
    P=$(canon "$P")
    MODE=$(echo "$INPUT" | jq -r '.tool_input.output_mode // "files_with_matches"')
    [ "$MODE" = "content" ] || exit 0
    # A search rooted above ~/org would sweep it too.
    case "$ORG/" in "$P"/*) deny "Content grep over $P would include ~/org." ;; esac
    under_org "$P" && ! allowed "$P" && ! opened "$P" && deny "Content grep in $P blocked."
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
    # From inside the folder a relative name would go unseen, so nothing opens there.
    under_org "$(canon "${CWD:-/}")" || { opened_cmd "$CMD" && exit 0; }
    # Counting greps only print numbers.
    READERS=$(printf '%s' "$REST" | sed -E 's/grep +-[a-zA-Z]*c[a-zA-Z]*//g')
    if printf '%s' "$READERS" | grep -qE '(^|[^a-zA-Z_-])(cat|head|tail|less|more|bat|sed|awk|rg|grep|emacs|emacsclient|python3?|perl|jq|strings|xxd|od|cp|rsync|tar|zip|base64|git|diff|sort|uniq|cut|tr)([^a-zA-Z_-]|$)'; then
      # The match is on the text, so a mention is refused like a read.
      deny "Bash command reads inside ~/org, or names it beside a reader word. If it only mentions the folder (a note, a commit message), write 'the org folder' instead of the path and run it again."
    fi
    ;;
esac
exit 0
