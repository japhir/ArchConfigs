#!/bin/bash
# Usage: test-org-open.sh <path to org-open>
# Runs the script at a pseudo-terminal, on a fixture HOME, with a stub `claude`
# first on PATH that only records what it was started with. No claude starts.

SCRIPT=$(readlink -f "${1:?usage: test-org-open.sh <path to org-open>}")
GUARD=$(dirname "$(readlink -f "$0")")/../agents/hooks/block-org-reads.sh
T=$(mktemp -d) || exit 1
trap 'rm -rf "$T"' EXIT
mkdir -p "$T/bin" "$T/home/org"
echo x > "$T/home/org/listed.org"
echo listed.org > "$T/home/org/.agent-open"

cat > "$T/bin/claude" <<'STUB'
#!/bin/bash
# The stub: the environment it was started with, its arguments, and what the
# guard says to a read of a listed file from below it.
tr '\0' '\n' < /proc/$$/environ |
  grep -E '^(ORG_OPEN|CLAUDE_CODE_SKIP_PROMPT_HISTORY|DISABLE_FEEDBACK_COMMAND|CLAUDE_CODE_DISABLE_FEEDBACK_SURVEY)=' |
  sort > "$OUT/env"
printf '<%s>\n' "$@" > "$OUT/args"
answer=$(jq -n --arg f "$HOME/org/listed.org" '{tool_name: "Read", tool_input: {file_path: $f}}' |
  bash "$GUARD")
# The guard says nothing to allow a read, and names its decision to refuse one.
if [ -z "$answer" ]; then echo allow; else
  jq -r .hookSpecificOutput.permissionDecision <<< "$answer"
fi > "$OUT/guard"
echo "stub claude started"
STUB
chmod +x "$T/bin/claude"

# Below the environment lines the stub also records how it was started: its
# process name, its process id and the command lines of everything above it.
cat >> "$T/bin/claude" <<'STUB'
cat /proc/$$/comm > "$OUT/comm"
echo $$ > "$OUT/pid"
p=$PPID
while [ "${p:-0}" -gt 1 ] && [ -r "/proc/$p/cmdline" ]; do
  tr '\0' ' ' < "/proc/$p/cmdline"; echo
  p=$(sed -n 's/^PPid:[[:space:]]*//p' "/proc/$p/status")
done > "$OUT/above"
STUB

# Runs a command on a new terminal, types the keys once it asks, prints what the
# terminal showed, and exits with the command's status.
cat > "$T/type.py" <<'PY'
import os, pty, select, signal, sys
keys = sys.argv[1].encode().decode("unicode_escape").encode()
pid, fd = pty.fork()
if pid == 0:
    os.execvp(sys.argv[2], sys.argv[2:])
with open(os.path.join(os.environ["OUT"], "started-pid"), "w") as f:
    f.write(f"{pid}\n")
seen, typed = b"", False
while True:
    if not select.select([fd], [], [], 10)[0]:
        os.kill(pid, signal.SIGKILL)
        seen += b"TIMEOUT"
        break
    try:
        chunk = os.read(fd, 4096)
    except OSError:
        break
    if not chunk:
        break
    seen += chunk
    if not typed and b"Press Enter" in seen:
        os.write(fd, keys)
        typed = True
status = os.waitpid(pid, 0)[1]
sys.stdout.write(seen.decode(errors="replace").replace("\r", ""))
sys.exit(os.waitstatus_to_exitcode(status) % 256)
PY

# A clean environment: this test itself may run inside a Claude session.
clean() {
  env -i PATH="$T/bin:/usr/bin:/bin" HOME="$T/home" OUT="$T/out" GUARD="$GUARD" "$@"
}
at_terminal() {  # $1: keys; rest: the command
  local keys=$1; shift
  rm -rf "$T/out"; mkdir "$T/out"
  clean python3 -I "$T/type.py" "$keys" "$@" > "$T/screen"
}

pass=0 fail=0
ok() {  # $1: label; rest: a test command
  local label=$1; shift
  if "$@"; then pass=$((pass + 1)); else fail=$((fail + 1)); printf 'FAIL %s\n' "$label"; fi
}
is() { [ "$(cat "$T/out/$1" 2>/dev/null)" = "$2" ]; }
shows() { grep -qF -- "$1" "$T/screen"; }
not_started() { [ ! -e "$T/out/env" ]; }

at_terminal '\n' "$SCRIPT" --model 'two words'
status=$?
ok 'enter: exit 0' [ "$status" = 0 ]
ok 'enter: check of managed settings printed' shows '/status'
ok 'enter: check of partner programme printed' shows 'Development Partner Program'
ok 'enter: the four variables reach claude' is env 'CLAUDE_CODE_DISABLE_FEEDBACK_SURVEY=1
CLAUDE_CODE_SKIP_PROMPT_HISTORY=1
DISABLE_FEEDBACK_COMMAND=1
ORG_OPEN=1'
ok 'enter: arguments passed on' is args '<--model>
<two words>'
# exec: the process he started is claude itself, with no shell of the script left.
ok 'enter: the process is named claude' is comm claude
ok 'enter: claude is the started process' is pid "$(cat "$T/out/started-pid")"
ok 'enter: no shell of the script above claude' eval 'head -n1 "$T/out/above" | grep -qF "$T/type.py"'
ok 'enter: the guard lets a listed file be read' is guard allow

# Started any other way the box stays closed.
rm -rf "$T/out"; mkdir "$T/out"
clean claude >/dev/null
ok 'plain claude: none of the variables' is env ''
ok 'plain claude: the guard refuses the listed file' is guard deny

refused() {  # $1: label; $2: keys; rest: the command
  local label=$1 keys=$2 status; shift 2
  at_terminal "$keys" "$@"
  status=$?
  ok "$label: no start" not_started
  ok "$label: non-zero exit" [ "$status" != 0 ]
  ok "$label: no hang" eval '! shows TIMEOUT'
}
refused 'Ctrl-C' '\x03' "$SCRIPT"
refused 'end of input' '\x04' "$SCRIPT"
refused 'text before enter' 'n\n' "$SCRIPT"
refused 'a space before enter' ' \n' "$SCRIPT"
refused 'an argument does not skip the wait' '\x04' "$SCRIPT" --yes
refused 'input is not a terminal' '\n' bash -c 'echo | "$1"' _ "$SCRIPT"
refused 'output is not a terminal' '\n' bash -c '"$1" > "$OUT/redirected"' _ "$SCRIPT"
refused 'inside a Claude session' '\n' env CLAUDECODE=1 "$SCRIPT"

rm -rf "$T/out"; mkdir "$T/out"
echo | clean setsid -w "$SCRIPT" > "$T/screen" 2>&1
status=$?
ok 'no terminal: no start' not_started
ok 'no terminal: non-zero exit' [ "$status" != 0 ]

printf '%s passed, %s failed\n' "$pass" "$fail"
[ "$fail" = 0 ]
