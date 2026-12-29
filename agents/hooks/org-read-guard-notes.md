# xow1: the org read guard blocks reads, not mentions

**xow1: ready, not landed.** Mentions of the org folder now pass and reads of it stay refused. Landing makes it live at once, and the step's done-when asks for Ilja's read of the table below first.

## Premises
- The hook and its test last changed in 662b112: **holds** for both files (`git log -- agents/hooks`).
- `~/.claude/hooks` resolves to `~/ArchConfigs/agents/hooks`: **holds** (`readlink -f`).
- The repo's check does not run the test file: **holds** (`wow.json` only starts the starter Emacs).
- `block-dangerous-git.sh` parses command lines: **holds**. I did not reuse its awk, because it turns blanks inside quotes into `_` and drops heredoc bodies, and this rule needs both.
- "Every case in your deny list is denied today": **false for some spellings**. `${HOME}/org`, `"$HOME"/org`, `~//org`, `~/./org`, relative paths, `~/or?/`, `~/{gtd,org}/`, a bare `< ~/org/x` and others got through at the base. They are refused now.
- My worktree was in `~/gtd`, so I made one in the code repo: `/home/japhir/ArchConfigs/.claude/worktrees/xow1`.

## Branch and checks
Branch `xow1`, base 67c8369. `master` has since moved to 3b61f20 with commits titled `org`, so it needs a rebase.
- `f4c9583` test: the cases. Red on the old hook: "80 passed, 36 failed". 20 of those are allow cases and 16 are deny cases.
- `4e308cb` fix: the rule. "116 passed, 0 failed".

How I ran the test: `bash agents/hooks/test-block-org-reads.sh agents/hooks/block-org-reads.sh`, with absolute paths. Adding `table` as a second argument prints the answers.

- **Whole repo check:** exit 0, once, at 4e308cb.
- **Random lines run for real:** a scratch script ran random bash lines in a made-up home folder, looking for one that the old rule refuses, the new one allows, and that prints the secret. It found none: `'regress': 0, 'old_deny': 36787, 'freed': 2057` (seed 2, 60000 lines; seed 1 with 20000 lines also gave 0). It used a Python copy of the old rule and has no git, wow or rg lines; I probed those by hand.
- **Fails closed:** with the Python file missing, every deny case still denies.
- **macOS:** unverified, not run there. The Python file parses as 3.8 syntax, and the shell part uses no new tools.
- **Time:** the whole test file takes 5.5 s, against 4.2 s with the old hook.
- `pgrep -fl` on both worktree paths printed nothing.

## New file: `agents/hooks/org-bash-reads.py`
**How it works:** it only looks closely at a line that names the folder and holds a reader word, or that redirects from the folder. It splits that line into simple commands and fills in `~`, `$HOME`, quotes, globs, `cd` and variables set on the line. The line passes only if every place naming the folder is known to print no contents: a commit message, a wow note, an echo, a search pattern, or an operand of `ls`, `wc` or `grep -c`. Any output from such a place must also not flow into another command or file that could open it.

**Why:** it lists what is harmless, not what is dangerous, so an unknown command or an unparseable line stays refused. `block-org-reads.sh` calls it and treats no answer as a refusal for any line containing "org".

## What a user sees
- **Before:** `Bash command reads inside ~/org.` **After:** `Bash command blocked: <reason>`, for example `cat is given the folder's path.` The rest of the message is unchanged.
- The answers in the table.

## Table for Ilja
`\n` marks a line break. The cwd is `/tmp` unless shown.

**Was refused, now allowed**

| Command | Today | New |
|---|---|---|
| `wow note "the guard on ~/org blocks git and grep"` | deny | allow |
| `wow note "keep ~/org private" && git status` | deny | allow |
| `wow note --as triage <<'EOF' \n grep over ~/org/todo.org is refused \n EOF` | deny | allow |
| `git commit -m "fix: ~/org is private"` | deny | allow |
| `git add a.sh && git commit -m "cat ~/org/x is refused" && git log --oneline \| head -3` | deny | allow |
| `git -C ~/ArchConfigs commit -am "say ~/org once"` | deny | allow |
| `git commit -m "$(cat <<'EOF' \n fix: sort ~/org/todo.org \n EOF \n )"` | deny | allow |
| `git commit -F - <<'EOF' \n fix: sort ~/org/todo.org \n EOF` | deny | allow |
| `echo "~/org is private" && cat ~/gtd/docs/SPEC.md` | deny | allow |
| `# not ~/org \n cat ~/gtd/docs/SPEC.md` | deny | allow |
| `grep -n '~/org' ~/ArchConfigs/myinit.org` | deny | allow |
| `grep -rn -e '~/org/' ~/ArchConfigs/agents` | deny | allow |
| `grep -n '~/org' ~/ArchConfigs/myinit.org \| head -5` | deny | allow |
| `rg -n '~/org' ~/ArchConfigs/agents` | deny | allow |
| `git -C ~/ArchConfigs grep -n '~/org'` | deny | allow |
| `ls ~/org && cat ~/gtd/docs/SPEC.md` | deny | allow |
| `wc -l ~/org/todo.org; git status` | deny | allow |
| `grep -c TODO ~/org/todo.org && git status` | deny | allow |
| `find ~/org -name '*.org' ; cat /etc/hostname` | deny | allow |
| `ln -s ~/org/todo.org ~/box-link && git -C ~/ArchConfigs status` | deny | allow |

**Got through, now refused**

| Command | Today | New |
|---|---|---|
| `cat ~/o"r"g/todo.org` | allow | deny |
| `cat ~/or\g/todo.org` | allow | deny |
| `cat ${HOME}/org/todo.org` | allow | deny |
| `cat "$HOME"/org/todo.org` | allow | deny |
| `cat ~//org/todo.org` | allow | deny |
| `cat ~/./org/todo.org` | allow | deny |
| `cat ~/gtd/../org/todo.org` | allow | deny |
| `cat org/todo.org` (cwd `~`) | allow | deny |
| `cat ../org/todo.org` (cwd `~/gtd`) | allow | deny |
| `cd ~ && cat org/todo.org` | allow | deny |
| `cat ~japhir/org/todo.org` | allow | deny |
| `cat ~/or?/todo.org` | allow | deny |
| `cat ~/{gtd,org}/todo.org` | allow | deny |
| `while read -r l; do echo "$l"; done < ~/org/todo.org` | allow | deny |
| `< ~/org/todo.org` | allow | deny |
| `cat ~/org/<allowlisted file>/../todo.org` | allow | deny |

**Unchanged, allowed**

| Command | Today | New |
|---|---|---|
| `ls ~/org` | allow | allow |
| `grep -c TODO ~/org/todo.org` | allow | allow |
| `cat ~/org-boxes/README.md` | allow | allow |
| `git -C $HOME/org-boxes status` | allow | allow |
| `cat ~/org.bak/notes.txt` | allow | allow |
| `cat ~/org_old/notes.txt` | allow | allow |
| `cat ~/organise/notes.txt` | allow | allow |
| `cat ~/gtd/docs/SPEC.md` | allow | allow |
| `cat notes.txt "~/gtd` | allow | allow |
| `f() { cat "$1"; }; f ~/gtd/x` | allow | allow |
| `cat ~/org/<allowlisted file>` | allow | allow |
| `grep -n TODO $HOME/org/<allowlisted file>` | allow | allow |

**Unchanged, refused**

| Command | Today | New |
|---|---|---|
| `cat ~/org/todo.org` | deny | deny |
| `head -3 $HOME/org/todo.org` | deny | deny |
| `tail /home/japhir/org/todo.org` | deny | deny |
| `grep -r TODO ~/org` | deny | deny |
| `ls ~/org \| sort` | deny | deny |
| `git -C ~/org` | deny | deny |
| `cat "$HOME/org"/todo.org` | deny | deny |
| `cat ~/org/'todo.org'` | deny | deny |
| `jq --from-file=$HOME/org/x.jq . a.json` | deny | deny |
| `cat ~/org/*.org` | deny | deny |
| `cp ~/org/todo.org /tmp/` | deny | deny |
| `cat \ \n ~/org/todo.org` | deny | deny |
| `git -C ~/org log -p` | deny | deny |
| `git --git-dir=$HOME/org/.git show` | deny | deny |
| `git -C ~/org commit -m "x"` | deny | deny |
| `git commit -F ~/org/todo.org` | deny | deny |
| `git diff --no-index /dev/null ~/org/todo.org` | deny | deny |
| `git grep --no-index -n TODO ~/org` | deny | deny |
| `cd ~/org && cat todo.org` | deny | deny |
| `cd ~/org \n cat todo.org` | deny | deny |
| `(cd ~/org; cat todo.org)` | deny | deny |
| `pushd ~/org; cat todo.org` | deny | deny |
| `cat todo.org` (cwd `~/org`) | deny | deny |
| `git log` (cwd `~/org/sub`) | deny | deny |
| `ls ~/org/*.org \| xargs cat` | deny | deny |
| `echo ~/org/todo.org \| xargs cat` | deny | deny |
| `grep -h '~/org' notes.txt \| sh` | deny | deny |
| `{ echo ~/org/todo.org; } \| xargs cat` | deny | deny |
| `(echo ~/org/todo.org) \| xargs cat` | deny | deny |
| `echo ~/org/todo.org \| sort --files0-from=-` | deny | deny |
| `echo ~/org/todo.org > /tmp/l; xargs cat < /tmp/l` | deny | deny |
| `git commit -m "~/org/todo.org"; cat $(git log -1 --format=%s)` | deny | deny |
| `find ~/org -name "*.org" -exec cat {} +` | deny | deny |
| `find ~/org -type f \| xargs grep TODO` | deny | deny |
| `wow note "~/org"; find ~ -name todo.org -exec cat {} +` | deny | deny |
| `grep -rn '~/org' ~` | deny | deny |
| `rg '~/org'` (cwd `~`) | deny | deny |
| `cat < ~/org/todo.org` | deny | deny |
| `sort <~/org/todo.org` | deny | deny |
| `wow note "$(cat ~/org/todo.org)"` | deny | deny |
| `git commit -m "$(< ~/org/todo.org)"` | deny | deny |
| ``git commit -m "x `cat ~/org/todo.org`"`` | deny | deny |
| `cat $(ls ~/org/*.org)` | deny | deny |
| `wow note <<EOF \n $(cat ~/org/todo.org) \n EOF` | deny | deny |
| `diff <(cat ~/org/a.org) /dev/null` | deny | deny |
| `d=~/org; cat $d/todo.org` | deny | deny |
| `export D=$HOME/org && cat $D/todo.org` | deny | deny |
| `d=$HOME; echo ~/org; cat $d/org/todo.org` | deny | deny |
| `for f in ~/org/*.org; do cat "$f"; done` | deny | deny |
| `set -- ~/org/todo.org; cat "$1"` | deny | deny |
| `ln -s ~/org/todo.org /tmp/t && cat /tmp/t` | deny | deny |
| `ln -s ~/org /tmp/ && cat /tmp/org/todo.org` | deny | deny |
| `ln ~/org/todo.org t && git add t` | deny | deny |
| `mv ~/org/todo.org /tmp/t; cat /tmp/t` | deny | deny |
| `emacs --batch --eval '(find-file "~/org/todo.org")'` | deny | deny |
| `emacsclient -e '(find-file "~/org/todo.org")'` | deny | deny |
| `python3 -c 'print(open("/home/japhir/org/todo.org").read())'` | deny | deny |
| `bash -c 'cat ~/org/todo.org'` | deny | deny |
| `sh -c "cat ~/org/todo.org"` | deny | deny |
| `env X=1 bash -c 'cat ~/org/todo.org'` | deny | deny |
| `bash <<'EOF' \n cat ~/org/todo.org \n EOF` | deny | deny |
| `python3 - <<'EOF' \n print(open("/home/japhir/org/a").read()) \n EOF` | deny | deny |
| `eval 'cat ~/org/todo.org'` | deny | deny |
| `sed 'r /home/japhir/org/todo.org' /dev/null` | deny | deny |
| `awk 'BEGIN { while ((getline l < "/home/japhir/org/a") > 0) print l }'` | deny | deny |
| `cat notes.txt "~/org` | deny | deny |
| `f() { cat "$1"; }; f ~/org/todo.org` | deny | deny |
| `cat ~/org/<allowlisted file> ~/org/todo.org` | deny | deny |

## What still gets through the Bash branch
The first four got through before too.
- **Lines that never spell the folder:** a script that reads it, a variable set before the line, or a search from above it (`grep -r x ~`, `find ~ -exec cat {} +`).
- **Shell text with an indirect spelling:** `bash -c 'cat ../org/x'`, or `eval cat $(...)`.
- **Readers missing from the word list:** `tac`, `nl`, `vim`, and `file -f ~/org/x`, which prints the file's lines as names.
- **Two-step reads:** a link or copy made by an earlier command.
- **Newly possible on a line that names the folder harmlessly:** code that builds the path from parts (`"/o"+"rg"`), or a script file run on the same line. Alone, each already passed before.

## Still refused though harmless (doubtful, so denied)
- `cat > file <<EOF` whose text names the folder. The Write tool does this without trouble.
- `sed` or `awk` with the folder's name in the script.
- `grep '~/org' f > out`, and a grep hit piped into `sed`.
- `x=$(wow note "... ~/org ...")`.
- `git log -S` or `--grep` with the name.
- `gh ... --body` naming it, beside a reader.
- Any reader given an unknown `$x` on a line that also names the folder.

## Decisions you might disagree with
- **A separate Python file**, not more shell or awk. Quotes, heredocs and path resolution need a real parser, and the hook already needed python3. The cost is its size: 710 lines by `git diff --cached --stat`.
- **I closed the spellings that got through**, although Ilja asked for less blocking. Your deny list says "any spelling and quoting", and each one is a true read. The alternative was to only report them.
- **`$(cat <<'EOF' ...)` counts as plain text**, against your sketch, which refuses any substitution that names the folder. It is the usual way agents pass a long commit message.

## Left and side-findings
- Nothing is left from the list.
- The test file is in no automatic check, so a later change to the hook can break it unseen.
- `grep -r x ~` and `file -f` on the folder are real holes from before. I left them open, because closing them blocks more, and that is Ilja's call.
- On a Mac, `~/Org` may be the same folder as `~/org`; neither version of the hook catches that (unverified).
