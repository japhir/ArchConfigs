#!/bin/bash
# Usage: test-block-org-reads.sh <path to block-org-reads.sh>
# Feeds each case as a Bash tool call and checks the answer: the hook always
# exits 0 and prints a "deny" decision when it blocks, nothing when it allows.

HOOK=${1:?usage: test-block-org-reads.sh <path to block-org-reads.sh>}
pass=0 fail=0
check() {
  local want=$1 label=$2 cmd=$3 got=allow
  jq -n --arg c "$cmd" '{tool_name: "Bash", cwd: "/tmp", tool_input: {command: $c}}' \
    | /bin/bash "$HOOK" 2>/dev/null | grep -q '"deny"' && got=deny
  if [ "$got" = "$want" ]; then pass=$((pass + 1)); else fail=$((fail + 1)); printf 'FAIL want %s got %s: %s\n' "$want" "$got" "$label"; fi
}

check deny  'cat a file in the folder'        'cat ~/org/todo.org'
check deny  '$HOME spelling'                  'head -3 $HOME/org/todo.org'
check deny  'absolute spelling'               "tail $HOME/org/todo.org"
check deny  'content grep over the folder'    'grep -r TODO ~/org'
check deny  'the folder, then a pipe'         'ls ~/org | sort'
check deny  'the folder at the end'           'git -C ~/org'
check deny  'the folder in quotes'            'cat "$HOME/org"/todo.org'

check allow 'listing is metadata'             'ls ~/org'
check allow 'a counting grep'                 'grep -c TODO ~/org/todo.org'
check allow 'a sibling whose name starts so'  'cat ~/org-boxes/README.md'
check allow 'a sibling, $HOME spelling'       'git -C $HOME/org-boxes status'
check allow 'a sibling with a dot'            'cat ~/org.bak/notes.txt'
check allow 'a sibling with an underscore'    'cat ~/org_old/notes.txt'
check allow 'a longer name'                   'cat ~/organise/notes.txt'
check allow 'unrelated'                       'cat ~/gtd/docs/SPEC.md'

printf '%s passed, %s failed\n' "$pass" "$fail"
[ "$fail" = 0 ]
