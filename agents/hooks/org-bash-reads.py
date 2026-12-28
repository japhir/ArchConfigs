"""Decide whether a Bash command reads inside the private org folder.

Called by block-org-reads.sh:  python3 -I org-bash-reads.py <folder> <allowlist> < tool-call.json
Prints "allow" or "deny <why>". The caller refuses when it prints anything else, so a crash or a
missing Python fails closed.

A line is looked at only when it names the folder and holds a word from READERS; every other line
passes. It is then split into its simple commands, and passes only when each place that names the
folder is one known to print none of its contents: a commit message, a wow note, a search pattern,
an operand of ls or wc. The lists below hold what is known to be harmless; a command they do not
know, and a line the parser cannot follow, is refused. Python 3.8 and up (macOS).
"""

import fnmatch
import json
import os
import re
import sys

READERS = re.compile(
    r"(^|[^a-zA-Z_-])(cat|head|tail|less|more|bat|sed|awk|rg|grep|emacs|emacsclient|python3?|perl|jq"
    r"|strings|xxd|od|cp|rsync|tar|zip|base64|git|diff|sort|uniq|cut|tr)([^a-zA-Z_-]|$)",
    re.M,
)
COUNTING_GREP = re.compile(r"grep +-[a-zA-Z]*c[a-zA-Z]*")

# Print names, sizes and dates, never contents: any operand may name the folder.
METADATA = {"ls", "wc", "file", "stat", "du", "test", "[", "[[", "basename", "dirname",
            "realpath", "readlink", "tree", "find"}
FIND_ACTS = re.compile(r"-(exec|execdir|ok|okdir|delete|fprint.*|fls|files0-from)$")
# Print nothing from a file they are given: an unknown $x among their words is harmless.
QUIET = {"rm", "mkdir", "rmdir", "touch", "chmod", "sleep", "true", "false", ":", "exit", "kill",
         "pwd", "date", "which", "type", "wait", "tr", "seq", "break", "continue", "read"}
# Read standard input as text; what is piped into them is printed, not opened.
FILTERS = {"head", "tail", "sort", "uniq", "wc", "cut", "cat", "tr", "grep", "egrep", "fgrep"}
WOW_TEXT = {"note", "edit", "answer", "move", "find"}
SHELLS = {"sh", "bash", "zsh", "dash", "ksh", "fish"}
RUNS_INPUT = {"xargs", "eval", "parallel", "source", ".", "pushd", "popd", "alias", "trap"}
WRAPPERS = {"env", "sudo", "doas", "nice", "timeout", "stdbuf", "setsid", "find", "watch"}
INTERPRETER = re.compile(r"(python[\d.]*|perl|ruby|node|emacs|emacsclient|[gmn]?awk|sed)$")
RESETS_VARS = {"read", "declare", "typeset", "local", "export", "unset", "mapfile", "readarray",
               "printf", "getopts", "let", "select"}
SWEEPS_CWD = {"git", "fd", "ag", "ack", "tar"}  # read the working folder without being told to

OPENERS = {"if", "then", "elif", "else", "do", "while", "until", "time", "!", "{",
           "command", "builtin", "nohup", "noglob"}
CLOSERS = {"}", "fi", "done"}
ASSIGN = re.compile(r"([A-Za-z_]\w*)(\+?)=")

# grep's and rg's options, so that the pattern is told from the files. One that is not here, or
# that takes a value here and not there, would misplace the pattern: then nothing is excused.
GREP_SHORT, GREP_VALUED = "abcEFGhHiIlLnoPqrRsTuUvVwxyzZ0123456789", "efmABCdD"
RG_SHORT, RG_VALUED = "abcFHiIlLnNoPpqsSuUvwx0", "efmABCgtTEjMrd"
LONG_FLAGS = re.compile(
    r"--(recursive|ignore-case|line-number|files-with-matches|files-without-match|count|only-matching"
    r"|fixed-strings|extended-regexp|perl-regexp|word-regexp|line-regexp|invert-match|no-messages"
    r"|with-filename|no-filename|quiet|hidden|no-ignore|smart-case|no-heading|heading|cached"
    r"|colou?r(=.*)?|(include|exclude|exclude-dir|glob|type|context|max-count|after-context"
    r"|before-context)=.*)$")


class Unparsed(Exception):
    pass


class Word:
    """One shell word: its text with ~ and $HOME filled in, and what that text cannot tell."""

    def __init__(self):
        self.text = ""
        self.unknown = False  # holds an expansion whose value is not on the line
        self.glob = False
        self.quoted = False


class Command:
    def __init__(self):
        self.words = []
        self.inputs = []  # words after <
        self.outputs = []  # words after >
        self.stdin = []  # texts of heredocs and here-strings
        self.quoted_stdin = True
        self.assigns = []
        self.group = None  # the span of commands a ) before this one closed
        self.next = None  # the next stage of the pipeline
        self.piped_in = self.piped_out = self.captured = self.leaks = False
        self.alone = False  # not in a group, a substitution, a pipeline or the background

    def blank(self):
        return not (self.words or self.inputs or self.outputs or self.stdin)


class Parser:
    def __init__(self, text, home):
        self.s = text
        self.home = home
        self.commands = []
        self.vars = {"HOME": home}
        self.heredocs = []

    def run(self):
        self.parse(0, "", False)
        return self.commands

    def at(self, i, what):
        return self.s.startswith(what, i)

    def parse(self, i, end, captured):
        s, n = self.s, len(self.s)
        cur, before = Command(), None

        def finish(sep):
            nonlocal cur, before
            cmd, cur = cur, Command()
            if cmd.blank() and cmd.group is None:
                return
            cmd.captured = captured
            cmd.piped_out = sep == "|"
            cmd.alone = not end and sep not in ("|", "&") and before is None
            if before is not None:
                cmd.piped_in = True
                before.next = cmd
            before = cmd if cmd.piped_out else None
            self.settle(cmd)

        while i < n:
            c = s[i]
            if end and c == end:
                finish("")
                return i + 1
            if c in " \t":
                i += 1
            elif c == "\n":
                finish("\n")
                i = self.read_heredocs(i + 1)
            elif self.at(i, "\\\n"):
                i += 2
            elif c == "#":
                while i < n and s[i] != "\n":
                    i += 1
            elif self.at(i, "&>"):
                i = self.redirect(cur, i + 1)
            elif self.at(i, "||") or self.at(i, "&&"):
                finish(s[i:i + 2])
                i += 2
            elif c == "|":
                finish("|")
                i += 2 if self.at(i, "|&") else 1
            elif c in ";&":
                finish(c)
                i += 1
            elif c == "(":
                if not cur.blank() or cur.group is not None:
                    # A keyword may stand before a subshell; a word before ( is a function.
                    if any(w.text not in OPENERS for w in cur.words) or cur.inputs or cur.outputs:
                        raise Unparsed("a parenthesis after a word")
                if self.at(i, "(("):
                    raise Unparsed("arithmetic")
                cur = Command()
                start = len(self.commands)
                i = self.parse(i + 1, ")", captured)
                cur.group = (start, len(self.commands))
            elif c == ")":
                raise Unparsed("a stray )")
            elif c in "<>":
                i = self.redirect(cur, i)
            else:
                word, i = self.word(i)
                if word.text.isdigit() and not word.quoted and i < n and s[i] in "<>":
                    continue  # a file descriptor
                if cur.group is not None:
                    raise Unparsed("a word after )")
                cur.words.append(word)
        if end:
            raise Unparsed("an open " + end)
        finish("")
        return i

    def settle(self, cmd):
        """Take keywords and assignments off the front, then file the command."""
        closed = False
        while cmd.words:
            text = cmd.words[0].text
            closed = closed or text in CLOSERS
            assign = ASSIGN.match(text)
            if text not in OPENERS and text not in CLOSERS and not assign:
                break
            word = cmd.words.pop(0)
            if assign:
                cmd.assigns.append(word)
                name, value = assign.group(1), text[assign.end():]
                known = not (word.unknown or word.glob or assign.group(2))
                if self.vars.get(name, value) != value or not known:
                    value = None
                self.vars[name] = value
        if closed or cmd.group:
            if cmd.piped_out or cmd.outputs:
                start, stop = cmd.group or (0, len(self.commands))
                for inner in self.commands[start:stop]:
                    inner.leaks = True
        if cmd.words:
            name = cmd.words[0].text
            if name in RESETS_VARS:
                self.vars = {k: None for k in self.vars if k != "HOME"}
                self.vars["HOME"] = self.home
                self.vars.update({w.text.split("=")[0]: None for w in cmd.words[1:]})
            elif name == "for" and len(cmd.words) > 1:
                self.vars[cmd.words[1].text] = None
        self.commands.append(cmd)

    def blanks(self, i):
        while i < len(self.s) and (self.s[i] in " \t" or self.at(i, "\\\n")):
            i += 2 if self.s[i] == "\\" else 1
        return i

    def redirect(self, cmd, i):
        if self.at(i, "<(") or self.at(i, ">("):
            raise Unparsed("process substitution")
        op = next(o for o in ("<<<", "<<-", "<<", "<&", "<>", ">>", ">&", ">|", "<", ">")
                  if self.at(i, o))
        i = self.blanks(i + len(op))
        word, after = self.word(i)
        if after == i:
            raise Unparsed("a redirect to nothing")
        if op in ("<<", "<<-"):
            self.heredocs.append((cmd, word, op == "<<-"))
        elif op == "<<<":
            cmd.stdin.append(word.text)
            cmd.quoted_stdin = cmd.quoted_stdin and not word.unknown
        elif op in ("<&", ">&") and re.match(r"(\d+-?|-)$", word.text):
            pass
        else:
            (cmd.inputs if op[0] == "<" else cmd.outputs).append(word)
        return after

    def read_heredocs(self, i):
        for cmd, word, tabs in self.heredocs:
            body = []
            while i < len(self.s):
                stop = self.s.find("\n", i)
                stop = len(self.s) if stop < 0 else stop
                line = self.s[i:stop]
                i = stop + 1
                if (line.lstrip("\t") if tabs else line) == word.text:
                    break
                body.append(line)
            text = "\n".join(body)
            if not word.quoted:
                if "$(" in text or "`" in text:
                    raise Unparsed("a substitution in a heredoc")
                cmd.quoted_stdin = cmd.quoted_stdin and "$" not in text
            cmd.stdin.append(text)
        self.heredocs = []
        return min(i, len(self.s))

    def word(self, i):
        s, n, w = self.s, len(self.s), Word()
        start = i
        while i < n and s[i] not in " \t\n;&|<>()":
            c = s[i]
            if c == "\\":
                if self.at(i, "\\\n"):
                    i += 2
                    continue
                w.text += s[i + 1:i + 2]
                w.quoted = True
                i += 2
            elif c == "'":
                stop = s.find("'", i + 1)
                if stop < 0:
                    raise Unparsed("an open quote")
                w.text += s[i + 1:stop]
                w.quoted = True
                i = stop + 1
            elif c == '"':
                i = self.double_quoted(w, i + 1)
            elif c in "$`":
                i = self.expansion(w, i, False)
            elif c == "~" and (i == start or s[i - 1] == "="):
                name = re.compile(r"~[^\s/;&|<>():\"'$]*").match(s, i).group()
                full = self.home if name == "~" else os.path.expanduser(name)
                w.unknown = w.unknown or full == name
                w.text += full
                i += len(name)
            else:
                # A lone {} is find's, not a brace list.
                if c in "*?[" or (c == "{" and not self.at(i, "{}")):
                    w.glob = True
                w.text += c
                i += 1
        return w, i

    def double_quoted(self, w, i):
        s, n = self.s, len(self.s)
        w.quoted = True
        while i < n:
            c = s[i]
            if c == '"':
                return i + 1
            if c == "\\" and s[i + 1:i + 2] in ("$", "`", '"', "\\", "\n"):
                w.text += s[i + 1].replace("\n", "")
                i += 2
            elif c in "$`":
                i = self.expansion(w, i, True)
            else:
                w.text += c
                i += 1
        raise Unparsed("an open quote")

    def expansion(self, w, i, quoted):
        s = self.s
        if s[i] == "`":
            stop = s.find("`", i + 1)
            if stop < 0 or "\\" in s[i:stop]:
                raise Unparsed("backticks")
            inner = Parser(s[i + 1:stop], self.home)
            for cmd in inner.run():
                cmd.captured, cmd.alone = True, False
                self.commands.append(cmd)
            w.unknown = True
            return stop + 1
        if self.at(i, "$((") or (not quoted and s[i + 1:i + 2] in ("'", '"')):
            raise Unparsed("arithmetic or an escaped string")
        if self.at(i, "$("):
            start, held, self.heredocs = len(self.commands), self.heredocs, []
            i = self.parse(i + 2, ")", True)
            self.heredocs = held
            made = self.commands[start:]
            # $(cat <<'EOF' ...) is the text of its heredoc, the usual way to pass a long message.
            if (len(made) == 1 and [x.text for x in made[0].words] == ["cat"] and made[0].stdin
                    and made[0].quoted_stdin and not made[0].inputs and not made[0].outputs
                    and not made[0].assigns):
                del self.commands[start:]
                w.text += made[0].stdin[-1]
            else:
                w.unknown = True
            return i
        name = re.compile(r"\$(?:\{(\w+)\}|([A-Za-z_]\w*))").match(s, i)
        if name:
            value = self.vars.get(name.group(1) or name.group(2))
            if value is None:
                w.unknown = True
            w.text += value or ""
            return name.end()
        if self.at(i, "${"):
            stop = s.find("}", i)
            body = s[i + 2:stop]
            if stop < 0 or re.search(r"[$`'\"{\\]", body):
                raise Unparsed("an expansion")
            w.text += body
            w.unknown = True
            return stop + 1
        if re.match(r"[\d@*#?$!-]", s[i + 1:i + 2]):
            w.unknown = True
            return i + 2
        w.text += "$"
        return i + 1


def braces(text):
    """The words a{b,c}d stands for; a list too long to spell out stays one pattern."""
    out, todo = [], [text]
    while todo:
        t = todo.pop()
        m = re.search(r"\{([^{}]*,[^{}]*)\}", t)
        if not m or len(todo) > 200:
            out.append(re.sub(r"\{[^{}]*\}", "*", t))
        else:
            todo += [t[:m.start()] + part + t[m.end():] for part in m.group(1).split(",")]
    return out


class Judge:
    def __init__(self, org, allowed, home, cwd):
        self.org, self.home = org, home
        self.roots = {org, os.path.realpath(org)}
        self.allowed = {os.path.join(org, rel) for rel in allowed}
        self.links = set()  # links the line makes into the folder
        self.cwds = {cwd}  # every folder the line may be working in
        self.named = False
        self.why = []
        self.feeds = False  # the folder's contents arrive by a redirect
        spelled = r"(?:~|\$HOME|\$\{HOME\}|%s)" % re.escape(home)
        self.listed = [re.compile(spelled + "/org/" + re.escape(rel) + r"(?![\w./-])")
                       for rel in allowed]
        self.mention = re.compile(spelled + r"[\"']?/[/.\"']*(?<=[/\"'])org(?:[^A-Za-z0-9._-]|$)")

    def strip(self, text):
        for listed in self.listed:
            text = listed.sub("", text)
        return text

    def names(self, text):
        return bool(self.mention.search(self.strip(text)))

    def inside(self, path, roots):
        for p in {os.path.normpath(path), os.path.realpath(path)}:
            if p in self.allowed and os.path.realpath(path) in self.allowed | {
                    os.path.realpath(a) for a in self.allowed}:
                continue
            if any(p == r or p.startswith(r + "/") for r in roots):
                return True
        return False

    def paths(self, word):
        """What the word may be as a path: itself, or the value in --opt=value and -Xvalue."""
        text = word.text
        if not text or len(text) > 4000 or "\0" in text:
            return
        found = [text]
        if "=" in text:
            found.append(text.split("=", 1)[1])
        if re.match(r"-[A-Za-z].", text):
            found.append(text[2:])
        for t in found:
            for cwd in self.cwds:
                yield t, os.path.join(cwd, t)

    def touches(self, word):
        """The word is certainly a path in the folder."""
        roots = self.roots | self.links
        for text, path in self.paths(word):
            if not word.glob:
                if text and self.inside(path, roots):
                    return True
                continue
            for p in braces(path):
                parts = os.path.normpath(p).split("/")
                for root in roots:
                    want = root.split("/")
                    if len(parts) >= len(want) and all(map(fnmatch.fnmatchcase, want, parts)):
                        return True
        return False

    def may_touch(self, word, links_too):
        """The word could be a path in the folder, or a folder above it."""
        above = self.roots | (self.links if links_too else set())
        for text, path in self.paths(word):
            if text.startswith("-") or not text:
                continue
            if word.glob:
                fixed = re.split(r"[*?\[{]", path)[0]
                head, _, tail = fixed.rpartition("/")
                for h in {os.path.normpath(head or "/"), os.path.realpath(head or "/")}:
                    start = h.rstrip("/") + "/" + tail
                    if any((r + "/").startswith(start) for r in above):
                        return True
            else:
                for p in {os.path.normpath(path), os.path.realpath(path)}:
                    if any((r + "/").startswith(p.rstrip("/") + "/") for r in above):
                        return True
        return False

    def is_mention(self, word):
        return self.names(word.text) or self.touches(word)

    def above_cwd(self):
        return any((r + "/").startswith(c.rstrip("/") + "/")
                   for c in self.cwds for r in self.roots)

    def refuse(self, why):
        self.why.append(why)

    def command(self, cmd, first):
        for word in cmd.assigns:
            if self.is_mention(word):
                self.named = True
                self.refuse("a variable holds the folder's path")
            if word.text.startswith(("HOME=", "CDPATH=", "IFS=")):
                self.refuse("the line changes how paths are read")
        words = cmd.words
        name = os.path.basename(words[0].text) if words else ""
        for word in cmd.inputs:
            if self.is_mention(word):
                self.named = True
                self.feeds = self.feeds or name not in METADATA
                self.refuse("a redirect from the folder")
            elif word.unknown or self.may_touch(word, True):
                self.refuse("a redirect from an unknown file")
        for word in cmd.outputs:
            if self.is_mention(word):
                self.named = True
                self.refuse("a redirect into the folder")
        if not words:
            return
        if name == "cd":
            return self.cd(cmd, first)

        texts = any(self.names(t) for t in cmd.stdin)
        mentions = [i for i, w in enumerate(words) if self.is_mention(w)]
        free, counts = self.harmless(name, cmd)
        self.named = self.named or bool(mentions) or texts
        for i, word in enumerate(words):
            if i in free:
                continue
            if i in mentions:
                return self.refuse("%s is given the folder's path" % name)
            if name in QUIET and i:
                continue
            if word.unknown:
                return self.refuse("%s is given a value the guard cannot see" % name)
            if i and self.may_touch(word, name != "git"):
                return self.refuse("%s is given a path that may take in the folder" % name)
        if texts and not self.takes_stdin(name, cmd):
            return self.refuse("%s is fed text that names the folder" % name)
        if (mentions or texts) and not self.stays(name, cmd, counts):
            return self.refuse("the output of %s goes on to another command or file" % name)
        self.runs_code(name, cmd)
        if self.above_cwd() and self.sweeps(name, words, free):
            self.refuse("%s searches a folder that holds it" % name)

    def cd(self, cmd, first):
        target = cmd.words[1] if len(cmd.words) > 1 else None
        if target is None:
            new = {self.home}
        elif len(cmd.words) > 2 or target.unknown or target.glob:
            return self.refuse("cd to a place the guard cannot see")
        elif target.text == "-":
            return
        else:
            if self.is_mention(target):
                self.named = True
                return self.refuse("cd into the folder")
            new = {os.path.normpath(os.path.join(c, target.text)) for c in self.cwds}
        if first and cmd.alone and all(map(os.path.isdir, new)):
            self.cwds = new
        else:
            self.cwds = self.cwds | new
        if len(self.cwds) > 64:
            self.refuse("too many changes of directory")

    def harmless(self, name, cmd):
        """The indexes of the words that open no file for reading, and whether only counts print."""
        words = cmd.words
        texts = [w.text for w in words]
        every = set(range(1, len(words)))
        if name == "echo" or (name == "printf" and texts[1:2] != ["-v"]):
            return every, False
        if name == "wow" and len(texts) > 1 and texts[1] in WOW_TEXT:
            return {i for i in every if not self.touches(words[i])}, False
        if name in METADATA:
            if any("files0" in t or (name == "file" and re.match(r"-[a-zA-Z]*f|--f", t))
                   or (name == "find" and FIND_ACTS.match(t)) for t in texts[1:]):
                return set(), False
            return every, False
        if name == "ln":
            return self.link(words), False
        if name in ("grep", "egrep", "fgrep"):
            return self.search(texts, 1, GREP_SHORT, GREP_VALUED)
        if name == "rg":
            return self.search(texts, 1, RG_SHORT, RG_VALUED)
        if name == "git":
            return self.git(texts), False
        return set(), False

    def git(self, texts):
        i = 1
        while i < len(texts) and texts[i] in ("-C", "--no-pager", "-P"):
            i += 2 if texts[i] == "-C" else 1
        sub = texts[i] if i < len(texts) else ""
        if sub == "grep":
            return self.search(texts, i + 1, GREP_SHORT, GREP_VALUED)[0]
        if sub not in ("commit", "tag"):
            return set()
        free, i = set(), i + 1
        while i < len(texts) and texts[i] != "--":
            if re.match(r"(--message|-[aqsnvi]*m)$", texts[i]):
                free.add(i + 1)
                i += 1
            elif re.match(r"(--message=|-[aqsnvi]*m)", texts[i]):
                free.add(i)
            i += 1
        return free

    def search(self, texts, i, short, valued):
        free, operands, given, counts = set(), [], False, False
        while i < len(texts):
            t = texts[i]
            if t == "--":
                operands += range(i + 1, len(texts))
                break
            if t.startswith("--"):
                if t.startswith("--regexp="):
                    free.add(i)
                    given = True
                elif not LONG_FLAGS.match(t):
                    return set(), False
                counts = counts or t == "--count"
            elif t.startswith("-") and t != "-":
                for at, flag in enumerate(t[1:], 2):
                    if flag in valued:
                        value = i if t[at:] else i + 1
                        if flag == "e":
                            free.add(value)
                            given = True
                        i = value
                        break
                    if flag not in short:
                        return set(), False
                    counts = counts or flag == "c"
            else:
                operands.append(i)
            i += 1
        if operands and not given:
            free.add(operands.pop(0))
        if counts:
            free |= set(operands)
        return free, counts

    def link(self, words):
        flags = [w.text for w in words[1:] if w.text.startswith("-")]
        operands = [i for i, w in enumerate(words) if i and not w.text.startswith("-")]
        if not flags or not all(re.match(r"-[sfnvT]+$", f) for f in flags) \
                or not any("s" in f for f in flags) or not operands:
            return set()
        sources = operands[:-1] or operands
        if any(self.is_mention(words[i]) for i in sources):
            here = "." if len(operands) == 1 else words[operands[-1]].text
            for cwd in self.cwds:
                dest = os.path.normpath(os.path.join(cwd, here))
                made = {dest}
                if os.path.isdir(dest) and not any(words[i].glob for i in sources):
                    made = {os.path.join(dest, os.path.basename(words[i].text.rstrip("/")))
                            for i in sources}
                    if any(re.search('[nT]', f) for f in flags):
                        made.add(dest)
                self.links |= made | {os.path.realpath(m) for m in made
                                      if not os.path.lexists(m)}
        return {i for i in operands if i in sources or not words[i].unknown}

    def takes_stdin(self, name, cmd):
        texts = [w.text for w in cmd.words]
        return ((name == "cat" and len(texts) == 1)
                or (name == "wow" and len(texts) > 1 and texts[1] in WOW_TEXT)
                or (name == "git" and "commit" in texts
                    and any(a in ("-F", "--file") and b == "-" for a, b in zip(texts, texts[1:]))))

    def stays(self, name, cmd, counts):
        """What the command prints ends on the terminal, at most cut or sorted on the way."""
        if cmd.captured or cmd.leaks or (cmd.piped_out and (name in METADATA or counts)):
            return False
        stage = cmd
        while True:
            if any(w.text != "/dev/null" for w in stage.outputs):
                return False
            if not stage.piped_out:
                return True
            stage = stage.next
            if stage is None or not stage.words or stage.words[0].text not in FILTERS \
                    or any(w.text.startswith("--f") for w in stage.words):
                return False

    def runs_code(self, name, cmd):
        """Commands that run text or open the names they are fed, on a line that names the folder."""
        texts = [w.text for w in cmd.words]
        if name in RUNS_INPUT:
            return self.refuse("%s runs what it is fed" % name)
        if name in WRAPPERS and any(os.path.basename(t) in SHELLS | RUNS_INPUT - {"."}
                                    for t in texts[1:]):
            return self.refuse("%s starts a shell" % name)
        if name in SHELLS and (cmd.piped_in or cmd.stdin or cmd.inputs or len(texts) == 1
                               or any(re.match(r"-[a-z]*[cs]", t) for t in texts[1:])):
            return self.refuse("%s runs text" % name)
        if INTERPRETER.match(name) and any(
                re.search(r"(^|[^\w.-])org([^\w.-]|$)", t) for t in texts[1:] + cmd.stdin):
            self.refuse("%s is given text that names a folder org" % name)

    def sweeps(self, name, words, free):
        texts = [w.text for w in words]
        if name == "git":
            return not {"commit", "add", "status"} & set(texts[1:])
        operands = [i for i, t in enumerate(texts) if i and not t.startswith("-") and i not in free]
        if name in ("rg", "find"):
            return not operands or name == "rg"
        if name in ("grep", "egrep", "fgrep"):
            return any(re.match(r"-[a-zA-Z]*[rRd]|--(recursive|deref|dir)", t) for t in texts[1:])
        return name in SWEEPS_CWD


def decide(call, org, allowed):
    text = (call.get("tool_input") or {}).get("command") or ""
    cwd = call.get("cwd") or "/"
    home = os.path.dirname(org)
    judge = Judge(org, allowed, home, cwd)
    reads = bool(READERS.search(COUNTING_GREP.sub("", judge.strip(text))))
    if judge.inside(cwd, judge.roots):
        return "deny it runs inside the folder." if reads else "allow"
    named = judge.names(text)
    try:
        commands = Parser(text, home).run()
    except Unparsed as gap:
        return "deny the guard cannot follow %s." % gap if named and reads else "allow"
    for i, cmd in enumerate(commands):
        judge.command(cmd, i == 0)
    if judge.why and (judge.feeds or (reads and (named or judge.named))):
        return "deny %s." % judge.why[0]
    return "allow"


def main():
    org, listing = sys.argv[1:3]
    allowed = []
    if os.path.isfile(listing):
        with open(listing, encoding="utf-8") as lines:
            allowed = [line.strip("\n") for line in lines if line.strip()]
    print(decide(json.load(sys.stdin), org, allowed))


if __name__ == "__main__":
    main()
