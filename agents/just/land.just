# Recipes every repo shares. A repo's justfile pulls them in with
#   import? '~/ArchConfigs/agents/just/land.just'
# (`import?`: a machine without this checkout, such as CI, skips it).

# land a worktree branch onto this one: rebase, check, fast-forward, clean up
land branch:
    #!/usr/bin/env bash
    set -euo pipefail
    here=$(git branch --show-current)
    if [ -z "$here" ] || [ "$here" = "{{branch}}" ]; then
        echo "check out the branch to land onto first"; exit 1
    fi
    # `local/*` names a branch that stays on this machine (real data, a personal setup).
    case "{{branch}}" in local/*) echo "{{branch}} is a local/ branch: it never lands"; exit 1 ;; esac
    git rev-parse --verify --quiet "refs/heads/{{branch}}" >/dev/null || { echo "no branch {{branch}}"; exit 1; }
    # A rebase that stopped on a conflict leaves its worktree on a detached HEAD:
    # name that worktree instead of reporting the branch as held by none.
    while read -r w; do
        d=$(git -C "$w" rev-parse --absolute-git-dir)
        for r in "$d/rebase-merge" "$d/rebase-apply"; do
            if [ -f "$r/head-name" ] && [ "$(cat "$r/head-name")" = "refs/heads/{{branch}}" ]; then
                echo "a rebase of {{branch}} is stopped in $w"
                echo "  resolve: fix the files, git add them, git -C $w rebase --continue; then just land {{branch}}"
                echo "  or undo: git -C $w rebase --abort"
                exit 1
            fi
        done
    done < <(git worktree list --porcelain | sed -n 's/^worktree //p')
    wt=$(git worktree list --porcelain | awk -v b="branch refs/heads/{{branch}}" '/^worktree /{w=substr($0, 10)} $0==b{print w}')
    [ -n "$wt" ] || { echo "no worktree holds {{branch}}: git worktree add <path> {{branch}} first"; exit 1; }
    [ -z "$(git -C "$wt" status --porcelain)" ] || { echo "$wt has uncommitted changes"; exit 1; }
    if ! git -C "$wt" rebase "$here"; then
        echo "the rebase of {{branch}} onto $here stopped in $wt"
        echo "  resolve: fix the files, git add them, git -C $wt rebase --continue; then just land {{branch}}"
        echo "  or undo: git -C $wt rebase --abort"
        exit 1
    fi
    # The repo's own gate, when it has one, runs on the rebased tree.
    if (cd "$wt" && just --summary 2>/dev/null) | tr ' ' '\n' | grep -qx check; then
        (cd "$wt" && just check)
    fi
    git merge --ff-only "{{branch}}"
    git worktree remove "$wt"
    git branch -d "{{branch}}"
