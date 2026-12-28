#!/bin/bash
# Usage: test-block-org-reads.sh <path to block-org-reads.sh> [table]
# Feeds each case as a Bash tool call and checks the answer: the hook always
# exits 0 and prints a "deny" decision when it blocks, nothing when it allows.
# No case is run, so no case reads a file. With "table", prints each case as
# <answer> TAB <command> instead, to set two versions of the hook side by side.

HOOK=${1:?usage: test-block-org-reads.sh <path to block-org-reads.sh> [table]}
TABLE=${2:-}
pass=0 fail=0
check() {  # <want> <label> <command> [cwd]
  local want=$1 label=$2 cmd=$3 cwd=${4:-/tmp} got=allow
  jq -n --arg c "$cmd" --arg d "$cwd" '{tool_name: "Bash", cwd: $d, tool_input: {command: $c}}' \
    | /bin/bash "$HOOK" 2>/dev/null | grep -q '"deny"' && got=deny
  if [ -n "$TABLE" ]; then
    case "$label" in 'an allowlisted'*) cmd="($label)" ;; esac   # its name stays in the list
    [ "$cwd" = /tmp ] || cmd="$cmd   [cwd $cwd]"
    printf '%s\t%s\n' "$got" "${cmd//$'\n'/ \\n }"
  fi
  if [ "$got" = "$want" ]; then pass=$((pass + 1)); else fail=$((fail + 1)); [ -n "$TABLE" ] || printf 'FAIL want %s got %s: %s\n' "$want" "$got" "$label"; fi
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

# Text that names the folder, beside a reader of something else.
check allow 'a note names it'                 'wow note "the guard on ~/org blocks git and grep"'
check allow 'a note, then git'                'wow note "keep ~/org private" && git status'
check allow 'a note on standard input'        $'wow note --as triage <<\'EOF\'\ngrep over ~/org/todo.org is refused\nEOF'
check allow 'a commit message names it'       'git commit -m "fix: ~/org is private"'
check allow 'a commit message, then a reader' 'git add a.sh && git commit -m "cat ~/org/x is refused" && git log --oneline | head -3'
check allow 'an all-in-one -am'               'git -C ~/ArchConfigs commit -am "say ~/org once"'
check allow 'a message from a heredoc'        $'git commit -m "$(cat <<\'EOF\'\nfix: sort ~/org/todo.org\nEOF\n)"'
check allow 'a message on standard input'     $'git commit -F - <<\'EOF\'\nfix: sort ~/org/todo.org\nEOF'
check allow 'an echo beside a reader'         'echo "~/org is private" && cat ~/gtd/docs/SPEC.md'
check allow 'a comment names it'              $'# not ~/org\ncat ~/gtd/docs/SPEC.md'

# The folder's name as a search pattern.
check allow 'a pattern'                       "grep -n '~/org' ~/ArchConfigs/myinit.org"
check allow 'a pattern after -e'              "grep -rn -e '~/org/' ~/ArchConfigs/agents"
check allow 'a pattern, cut short'            "grep -n '~/org' ~/ArchConfigs/myinit.org | head -5"
check allow 'a pattern to rg'                 "rg -n '~/org' ~/ArchConfigs/agents"
check allow 'a pattern to git grep'           "git -C ~/ArchConfigs grep -n '~/org'"

# Metadata of the folder, beside a reader of another place.
check allow 'a listing, then a reader'        'ls ~/org && cat ~/gtd/docs/SPEC.md'
check allow 'a word count, then git'          'wc -l ~/org/todo.org; git status'
check allow 'a counting grep, then git'       'grep -c TODO ~/org/todo.org && git status'
check allow 'a find by name, then a reader'   "find ~/org -name '*.org' ; cat /etc/hostname"
check allow 'a link into it, then git'        'ln -s ~/org/todo.org ~/box-link && git -C ~/ArchConfigs status'

# The path in any spelling and quoting.
check deny  'single quotes round the rest'    "cat ~/org/'todo.org'"
check deny  'quotes inside a component'       'cat ~/o"r"g/todo.org'
check deny  'a backslash'                     'cat ~/or\g/todo.org'
check deny  'braces'                          'cat ${HOME}/org/todo.org'
check deny  'quotes round the variable'       'cat "$HOME"/org/todo.org'
check deny  'a double slash'                  'cat ~//org/todo.org'
check deny  'a dot component'                 'cat ~/./org/todo.org'
check deny  'up and down again'               'cat ~/gtd/../org/todo.org'
check deny  'relative to the home folder'     'cat org/todo.org' "$HOME"
check deny  'relative to a sibling'           'cat ../org/todo.org' "$HOME/gtd"
check deny  'after a cd home'                 'cd ~ && cat org/todo.org'
check deny  'the user name'                   "cat ~$(id -un)/org/todo.org"
check deny  'in an option'                    'jq --from-file=$HOME/org/x.jq . a.json'
check deny  'a glob inside it'                'cat ~/org/*.org'
check deny  'a glob that matches it'          'cat ~/or?/todo.org'
check deny  'a brace list'                    'cat ~/{gtd,org}/todo.org'
check deny  'a copy'                          'cp ~/org/todo.org /tmp/'
check deny  'a continued line'                $'cat \\\n  ~/org/todo.org'

# Git, and changes of directory.
check deny  'git -C'                          'git -C ~/org log -p'
check deny  'git --git-dir'                   'git --git-dir=$HOME/org/.git show'
check deny  'git -C, then a message'          'git -C ~/org commit -m "x"'
check deny  'a message read from it'          'git commit -F ~/org/todo.org'
check deny  'git diff --no-index'             'git diff --no-index /dev/null ~/org/todo.org'
check deny  'git grep --no-index'             'git grep --no-index -n TODO ~/org'
check deny  'cd, then a reader'               'cd ~/org && cat todo.org'
check deny  'cd on a line of its own'         $'cd ~/org\ncat todo.org'
check deny  'cd in a subshell'                '(cd ~/org; cat todo.org)'
check deny  'pushd'                           'pushd ~/org; cat todo.org'
check deny  'cwd is the folder'               'cat todo.org' "$HOME/org"
check deny  'cwd is below the folder'         'git log' "$HOME/org/sub"

# Paths that reach a reader by another way.
check deny  'a listing into xargs'            'ls ~/org/*.org | xargs cat'
check deny  'an echo into xargs'              'echo ~/org/todo.org | xargs cat'
check deny  'a pattern hit into a shell'      "grep -h '~/org' notes.txt | sh"
check deny  'a group into xargs'              '{ echo ~/org/todo.org; } | xargs cat'
check deny  'a subshell into xargs'           '(echo ~/org/todo.org) | xargs cat'
check deny  'a list of names into sort'       'echo ~/org/todo.org | sort --files0-from=-'
check deny  'a list by way of a file'         'echo ~/org/todo.org > /tmp/l; xargs cat < /tmp/l'
check deny  'a message back out of git'       'git commit -m "~/org/todo.org"; cat $(git log -1 --format=%s)'
check deny  'find -exec'                      'find ~/org -name "*.org" -exec cat {} +'
check deny  'find into xargs'                 'find ~/org -type f | xargs grep TODO'
check deny  'find from above, beside a note'  'wow note "~/org"; find ~ -name todo.org -exec cat {} +'
check deny  'a search from above it'          "grep -rn '~/org' ~"
check deny  'a search from a cwd above it'    "rg '~/org'" "$HOME"
check deny  'a redirect'                      'cat < ~/org/todo.org'
check deny  'a redirect, no blank'            'sort <~/org/todo.org'
check deny  'a redirect into a loop'          'while read -r l; do echo "$l"; done < ~/org/todo.org'
check deny  'a redirect alone'                '< ~/org/todo.org'
check deny  'a substitution'                  'wow note "$(cat ~/org/todo.org)"'
check deny  'a redirect in a substitution'    'git commit -m "$(< ~/org/todo.org)"'
check deny  'backticks in a message'          'git commit -m "x `cat ~/org/todo.org`"'
check deny  'a substitution as an operand'    'cat $(ls ~/org/*.org)'
check deny  'a substitution in a heredoc'     $'wow note <<EOF\n$(cat ~/org/todo.org)\nEOF'
check deny  'process substitution'            'diff <(cat ~/org/a.org) /dev/null'
check deny  'a variable'                      'd=~/org; cat $d/todo.org'
check deny  'an exported variable'            'export D=$HOME/org && cat $D/todo.org'
check deny  'a variable in two parts'         'd=$HOME; echo ~/org; cat $d/org/todo.org'
check deny  'a loop over the files'           'for f in ~/org/*.org; do cat "$f"; done'
check deny  'a positional parameter'          'set -- ~/org/todo.org; cat "$1"'
check deny  'a link, then a read of it'       'ln -s ~/org/todo.org /tmp/t && cat /tmp/t'
check deny  'a link in a folder, then a read' 'ln -s ~/org /tmp/ && cat /tmp/org/todo.org'
check deny  'a hard link'                     'ln ~/org/todo.org t && git add t'
check deny  'a move out, then a read'         'mv ~/org/todo.org /tmp/t; cat /tmp/t'

# Interpreters and shells given text that names it.
check deny  'emacs --eval'                    "emacs --batch --eval '(find-file \"~/org/todo.org\")'"
check deny  'emacsclient -e'                  "emacsclient -e '(find-file \"~/org/todo.org\")'"
check deny  'python3 -c'                      "python3 -c 'print(open(\"$HOME/org/todo.org\").read())'"
check deny  'bash -c'                         "bash -c 'cat ~/org/todo.org'"
check deny  'sh -c'                           'sh -c "cat ~/org/todo.org"'
check deny  'env, then a shell'               "env X=1 bash -c 'cat ~/org/todo.org'"
check deny  'a shell on a heredoc'            $'bash <<\'EOF\'\ncat ~/org/todo.org\nEOF'
check deny  'python on a heredoc'             $'python3 - <<\'EOF\'\nprint(open("'"$HOME"$'/org/a").read())\nEOF'
check deny  'eval'                            "eval 'cat ~/org/todo.org'"
check deny  'a sed script that reads it'      "sed 'r $HOME/org/todo.org' /dev/null"
check deny  'an awk script that reads it'     "awk 'BEGIN { while ((getline l < \"$HOME/org/a\") > 0) print l }'"

# A line the parser cannot follow stays refused when it names the folder.
check deny  'an open quote'                   'cat notes.txt "~/org'
check deny  'a function'                      'f() { cat "$1"; }; f ~/org/todo.org'
check allow 'an open quote elsewhere'         'cat notes.txt "~/gtd'
check allow 'a function elsewhere'            'f() { cat "$1"; }; f ~/gtd/x'

# The files of org-read-allowlist.txt; the names stay in that file.
LISTED=$(grep -m1 . "$(dirname "$HOOK")/org-read-allowlist.txt")
if [ -n "$LISTED" ]; then
  check allow 'an allowlisted file'                 "cat ~/org/$LISTED"
  check allow 'an allowlisted file, HOME spelling'  "grep -n TODO \$HOME/org/$LISTED"
  check deny  'an allowlisted file and another'     "cat ~/org/$LISTED ~/org/todo.org"
  check deny  'an allowlisted name as a way in'     "cat ~/org/$LISTED/../todo.org"
fi

[ -n "$TABLE" ] && exit 0
printf '%s passed, %s failed\n' "$pass" "$fail"
[ "$fail" = 0 ]
