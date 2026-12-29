#!/bin/bash
# Usage: test-block-org-reads.sh <path to block-org-reads.sh>
# Feeds each case as a tool call and checks the answer: the hook always
# exits 0 and prints a "deny" decision when it blocks, nothing when it allows.
# Runs on a fixture HOME with invented files, never on the real org folder.

HOOK=$(readlink -f "${1:?usage: test-block-org-reads.sh <path to block-org-reads.sh>}")
T=$(readlink -f "$(mktemp -d)")
trap 'rm -rf "$T"' EXIT
export HOME="$T/home"
unset ORG_OPEN
O="$HOME/org"
mkdir -p "$O/projects/sub" "$O/iljline" "$O/shut" "$O/linked" "$HOME/elsewhere"
touch "$O"/{todo,secret,projects/a,projects/sub/b,iljline/x,shut/y,linked/z}.org "$O/todo.org_archive"
ln -s "$O/secret.org" "$O/projects-link.org"
ln -s "$O/secret.org" "$O/linked/out.org"
LIST="$O/.agent-open"

# The hook asks what the nearest process named claude was started with, so each
# case runs under a stand-in of that name. LATE is a session started closed that
# gains the variable afterwards, as an edit to a settings file's "env" does.
mkdir "$T/late"
printf '#!/bin/bash\n/bin/bash "%s"\nexit 0\n' "$HOOK" > "$T/claude"
printf '#!/bin/bash\nexport ORG_OPEN=1\n/bin/bash "%s"\nexit 0\n' "$HOOK" > "$T/late/claude"
chmod +x "$T/claude" "$T/late/claude"
CLOSED=("$T/claude") LATE=("$T/late/claude") OPEN=(env ORG_OPEN=1 "$T/claude")
SESSION=("${CLOSED[@]}")

pass=0 fail=0
verdict() {  # $1: want, $2: label, stdin: the tool call
  local got=allow
  "${SESSION[@]}" 2>/dev/null | grep -q '"deny"' && got=deny
  if [ "$got" = "$1" ]; then pass=$((pass + 1)); else fail=$((fail + 1)); printf 'FAIL want %s got %s: %s\n' "$1" "$got" "$2"; fi
}
check() { verdict "$1" "$2" < <(jq -n --arg c "$3" --arg d "${4:-/tmp}" '{tool_name: "Bash", cwd: $d, tool_input: {command: $c}}'); }
read_() { verdict "$1" "$2 (Read)" < <(jq -n --arg f "$3" '{tool_name: "Read", cwd: "/tmp", tool_input: {file_path: $f}}'); }
grep_() { verdict "$1" "$2 (Grep)" < <(jq -n --arg p "$3" '{tool_name: "Grep", cwd: "/tmp", tool_input: {pattern: "x", path: $p, output_mode: "content"}}'); }

today() {  # $1: which session; the same answers in each of them
  check deny  "$1: cat a file in the folder"        'cat ~/org/secret.org'
  check deny  "$1: \$HOME spelling"                 'head -3 $HOME/org/secret.org'
  check deny  "$1: absolute spelling"               "tail $HOME/org/secret.org"
  check deny  "$1: content grep over the folder"    'grep -r TODO ~/org'
  check deny  "$1: the folder, then a pipe"         'ls ~/org | sort'
  check deny  "$1: the folder at the end"           'git -C ~/org'
  check deny  "$1: the folder in quotes"            'cat "$HOME/org"/secret.org'
  check deny  "$1: a reader inside the folder"      'cat secret.org' "$O"
  read_ deny  "$1: a file"                          "$O/secret.org"
  grep_ deny  "$1: the folder"                      "$O"
  grep_ deny  "$1: a folder above"                  "$HOME"

  check allow "$1: listing is metadata"             'ls ~/org'
  check allow "$1: a counting grep"                 'grep -c TODO ~/org/secret.org'
  check allow "$1: a sibling whose name starts so"  'cat ~/org-boxes/README.md'
  check allow "$1: a sibling, \$HOME spelling"      'git -C $HOME/org-boxes status'
  check allow "$1: a sibling with a dot"            'cat ~/org.bak/notes.txt'
  check allow "$1: a sibling with an underscore"    'cat ~/org_old/notes.txt'
  check allow "$1: a longer name"                   'cat ~/organise/notes.txt'
  check allow "$1: unrelated"                       'cat ~/gtd/docs/SPEC.md'
  check allow "$1: an allowlisted file"             'cat ~/org/gtd-build.org'
  read_ allow "$1: an allowlisted file"             "$O/gtd-build.org"
  read_ allow "$1: an allowlisted household file"   "$O/iljline/recepten.org"
}
shut() {  # $1: why; files the list would open stay refused
  check deny "$1: a listed file"            'cat ~/org/todo.org'
  read_ deny "$1: a listed file"            "$O/todo.org"
  read_ deny "$1: a file in a listed folder" "$O/projects/a.org"
  grep_ deny "$1: a listed folder"          "$O/projects"
}

# No newline at the end, on purpose: the last line still counts.
printf '%s\n' todo.org '' projects/ shut linked/ projects-link.org iljline/ iljline/x.org ../elsewhere/ projects/../secret.org / ./ > "$LIST"
printf 'last.org' >> "$LIST"

today closed; shut closed
check deny 'closed: a roundabout spelling of an allowlisted file' 'cat ~/org/projects/../gtd-build.org'
SESSION=("${LATE[@]}");  today 'switch set later'; shut 'switch set later'
SESSION=(env ORG_OPEN= "$T/claude"); shut 'switch empty'

SESSION=("${OPEN[@]}"); today open
read_ allow 'open: a listed file'                   "$O/todo.org"
read_ allow 'open: the last line'                   "$O/last.org"
read_ allow 'open: a file in a listed folder'       "$O/projects/a.org"
read_ allow 'open: deeper in a listed folder'       "$O/projects/sub/b.org"
grep_ allow 'open: a listed file'                   "$O/todo.org"
grep_ allow 'open: a listed folder'                 "$O/projects"
check allow 'open: a listed file'                   'cat ~/org/todo.org'
check allow 'open: $HOME spelling, quoted'          'head -3 "$HOME/org/todo.org"'
check allow 'open: absolute spelling'               "tail $O/todo.org"
check allow 'open: two listed files'                'cat ~/org/todo.org ~/org/projects/a.org'
check allow 'open: a listed folder'                 'grep -rn TODO ~/org/projects/'
check allow 'open: a pattern with a bar, a pipe'    "grep -nE 'TODO|NEXT' ~/org/todo.org | head -20"

read_ deny  'open: the list itself'                 "$LIST"
read_ deny  'open: a name that starts like a listed one' "$O/todo.org_archive"
check deny  'open: a name that starts like a listed one' 'cat ~/org/todo.org_archive'
check deny  'open: a listed file and one that is not' 'cat ~/org/todo.org ~/org/secret.org'
check deny  'open: the same, the longer name first' 'cat ~/org/todo.org_archive ~/org/todo.org'
read_ deny  'open: a folder listed without its slash' "$O/shut/y.org"
grep_ deny  'open: a folder listed without its slash' "$O/shut"
read_ deny  'open: the household folder, listed'    "$O/iljline/x.org"
grep_ deny  'open: the household folder, listed'    "$O/iljline"
check deny  'open: the household folder, listed'    'cat ~/org/iljline/x.org'
read_ deny  'open: climbing out of a listed folder' "$O/projects/../secret.org"
check deny  'open: climbing out of a listed folder' 'cat ~/org/projects/../secret.org'
check deny  'open: climbing out by cd'              'cd ~/org/projects/ && cat ../secret.org'
check deny  'open: climbing out by braces'          'cat ~/org/projects/{a.org,../secret.org}'
check deny  'open: climbing out behind a quote'     'cat ~/org/projects/"../secret.org"'
check allow 'open: a listed and an allowlisted file' 'cat ~/org/todo.org ~/org/gtd-build.org'
check deny  'open: a wildcard'                     'cat ~/org/*.org'
read_ deny  'open: a listed symlink'                "$O/projects-link.org"
check deny  'open: a listed symlink'                'cat ~/org/projects-link.org'
read_ deny  'open: a symlink in a listed folder'    "$O/linked/out.org"
grep_ deny  'open: a listed folder holding a symlink' "$O/linked"
check deny  'open: a listed folder holding a symlink' 'grep -R x ~/org/linked/'
check deny  'open: an edit of a listed file'        "sed -i s/a/b/ ~/org/todo.org"
check deny  'open: a copy over a listed file'       'cp /tmp/x ~/org/todo.org'
check deny  'open: a reader writing to a listed file' 'cat /tmp/x > ~/org/todo.org'
check deny  'open: a substitution'                  'cat ~/org/todo.org $(git -C ~/org log)'
check deny  'open: a second command'                'cat ~/org/todo.org; python3 x.py'
check deny  'open: a listed file, from inside the folder' 'cat ~/org/todo.org secret.org' "$O"

: > "$LIST"; shut 'open, empty list'
rm "$LIST"; shut 'open, no list'

printf '%s passed, %s failed\n' "$pass" "$fail"
[ "$fail" = 0 ]
