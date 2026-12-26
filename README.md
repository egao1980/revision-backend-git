# revision-backend-git

[revision-protocol](https://github.com/egao1980/revision-protocol) backend over the **git CLI** (no libgit2 / gitoxide), for [cl-stack](https://github.com/egao1980/cl-stack) (`stack-rev-git`).

Capability brief: [`cl-stack/docs/capabilities/revision-backend-git.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/revision-backend-git.md) · plan: [HARNESS-PLAN.md](https://github.com/egao1980/cl-workspace/blob/main/docs/HARNESS-PLAN.md) Track V.

Version **0.7.1** — with a separate `pushurl`, `push-remote` takes the lease and `remote-update-old` from the repository pushed to, so a permitted force or deletion there works (#25). 0.7.0 — `push-remote` forces or deletes a remote ref only when `permit-force-p` allows it: `+` refspecs, `:DST`, a `+` in the remote's configured push refspecs (#20); a refspec that matches nothing signals `git-command-error`. 0.6.0 — remotes: `clone-repository`, `fetch-remote`, `push-remote` (see [Remotes](#remotes)) (#13). 0.5.2 — loads with cl-stack-pathlib **0.19.0**: `fs-walk` on a revision filesystem takes `:limit` (at most N listed files and directories, breadth-first) (#15). 0.5.1 — loads with cl-stack-pathlib 0.7.0: the read-only revision filesystem accepts `fs-write-atomic :mode` and refuses `fs-chmod` with `unsupported-operation` (#10). 0.5.0 — revision-protocol 0.4.0: ref names starting with `refs/` are used as given (CAS on custom namespaces such as `refs/cl-stack-code/plans/<id>`, `refs/tags/<name>` is a tag; `list-refs :prefix "refs/…"` lists full names), short names keep `refs/heads/` (#8); `commit-revision :expected` without `:ref` signals `revision-error`; `tag-rewrite-p` is T and `tag-revision` offers `replace-annotation` on a same-target tag (new tag object via `mktag`, moved with `update-ref NEW OLD`). 0.4.0 — minimum git **2.56.0**, `replay-revisions` unconditional (`*replay-git-version*` / `git-replay-p` removed); working-copy drift checks keep a per-worktree stat index (`<git dir>/rbg-stat-index`) under git's racy-git rule, so only changed files are hashed, and tree writes touch only the paths that differ. 0.3.0 — milestone **V1**: projections (virtual trees and materialized linked worktrees), `project-merge` via `merge-tree --write-tree`, `commit-projection` with conflict restarts, `apply-patch` in a temp index, `plan-transition` / `execute-plan` / `project-plan` (`:exact`, `:shadow`), linked worktrees, `replay-revisions`. Brief: [revision-backend-git.md § V1](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/revision-backend-git.md#v1--locked). V0 (0.2.x): a [revision-protocol](https://github.com/egao1980/revision-protocol) store, working copy and read-only revision filesystem over the **git CLI** (no libgit2); revision-filesystem globs go through cl-stack-pathlib 0.6.1's generic `fs-glob`. Requires process-protocol 0.3.0 / process-backend-uiop 0.2.0.

## V0 surface

- **`git-store`** (a `revision-store`): `make-git-store path &key git env permit-force`. Revisions are commits (full hash ids; parents in order; recorded-at = committer date, valid-at = author date; content = tree id). Refs: `refs/heads/*` movable, `refs/tags/*` tags; CAS through `update-ref <ref> <new> <old>`. Graph walks through `rev-list`, `merge-base`, `merge-base --is-ancestor`. Content is `:state`: tree values of [diff-protocol](https://github.com/egao1980/diff-protocol); `state-diff` from `diff-tree -z -M --name-status` (`:summary`) and `git diff` → `parse-diff :unified` (`:changes`, `:content`), binary files as whole-file changes.
- **`git-working-copy`** (a `revision-target`): stamp = HEAD or a private ref (`:stamp-ref "refs/checkpoints/x"`); `target-state` = what `git add -A` would record; `target-drift`; `capture-revision` through a temporary index (worktree and real index untouched).
- **`revision-filesystem`**: a read-only [cl-stack-pathlib](https://github.com/egao1980/cl-stack-pathlib) filesystem over one commit (`ls-tree` / `cat-file --batch-command`), so pathlib tools read any revision: `(revision-path store "main" "/src/x.lisp")`.
- **`run-git`**, parsers `parse-status-porcelain-v2`, `parse-name-status`, `parse-ls-tree`.
- **Conditions:** the protocol's own (`revision-not-found`, `ambiguous-revision`, `ref-conflict`, `tag-immutable`, `revision-error`) plus `vc-tool-version-error` (tool / found / required; revision-protocol's symbol, re-exported) and `git-command-error` (command / exit-code / stderr).

Every git command runs with `LC_ALL=C GIT_TERMINAL_PROMPT=0 GIT_CONFIG_NOSYSTEM=1 GIT_OPTIONAL_LOCKS=0`, `-c core.quotepath=off`, and `-z --no-color --no-ext-diff` where git accepts them.

**git ≥ 2.56.0** (`*minimum-git-version*`): the oldest git on the CI runners (probed 2026-11-20 by the `git-version` workflow: ci-base 2.56.1, ubuntu-latest 2.56.1, macos-latest 2.56.0, windows-latest 2.56.1.windows.1). Older git signals `vc-tool-version-error` from `make-git-store`.

```lisp
(stack-rev-git:with-git-store (s #p"/path/to/repo/")
  (stack-rev:walk-revisions s (stack-rev:rev-ref "main") :order :first-parent)
  (stack-rev:state-diff s "main~1" "main" :level :summary))
```

## Remotes

Backend-level API (git's own refspec syntax). Every command runs with the fixed environment above, so git never prompts (`GIT_TERMINAL_PROMPT=0`).

```lisp
(clone-repository url path &key bare branch depth git env permit-force progress) ; → git-store
(fetch-remote store &key (remote "origin") refspecs prune progress)               ; → list of remote-update
(push-remote store &key (remote "origin") refspecs progress)                      ; → list of remote-update
```

- **`clone-repository`**: `git clone [--bare] [--branch B] [--depth N] -- URL PATH`, then `make-git-store` with `:git :env :permit-force`. The git version check runs first. A failed clone (non-empty target, no repository at URL) signals `git-command-error`.
- **`fetch-remote`**: `git fetch --porcelain [--prune] -- REMOTE REFSPECS…`. `:refspecs nil` = the remote's configured refspecs. Lists only the local refs git changed (up to date → NIL). Unknown remote → `git-command-error`.
- **`push-remote`**: `:refspecs` is a required non-empty list (else `type-error`). `git ls-remote` records the ids where the push goes (the push URL) first, then `git push --porcelain -- REMOTE REFSPECS…`. Up-to-date refs are listed too.
- **Force gate**: rewriting or deleting a remote ref needs `permit-force-p`.
  - `"+main"` is pushed without the `+`. A rejected ref is then forced with a lease when permitted (no condition), else it signals `push-rejected`.
  - `":main"` not permitted signals `push-rejected` (reason `"deletion not permitted"`) before anything is pushed; permitted, it deletes with a lease on the id seen.
  - Several push URLs: each gets the push, a ref is listed once (`-old` from the first). A ref with different ids there is never forced or deleted: `push-rejected`, no restart.
  - A `+` in `remote.<name>.push` never forces; the mapping still picks the destination (resolved with a dry run, one more connection).
  - Options (`"--force"`, `"--mirror"`, `"--delete"`) are read as refspecs and fail with `git-command-error`. `run-git` is not gated.
- **`remote-update`** (`remote-update-p`): `remote-update-ref` (full ref: the local ref for fetch, the remote's destination for push), `-old` (full id, NIL when absent; for push the id `ls-remote` showed), `-new` (full id, NIL when deleted; for push the source's commit id), `-status` — `:new :fast-forward :forced :deleted :up-to-date`, from git's porcelain flag column.
- **`push-rejected`** (a `revision-error`): `push-rejected-remote`, `-ref` (full destination ref), `-reason` (git's text, e.g. `"non-fast-forward"`). The rejected refs keep their ids on the remote; refs git accepted in the same push are updated.
- **Restart `force`** on `push-rejected`, present only when `(permit-force-p store dst)` holds for the destination as written in each rejected ref's refspec (`"main"` for `"main"`, `"refs/heads/x"` for `"a:refs/heads/x"`; the full ref for a pattern, `:`, `HEAD` or a configured mapping). It pushes the rejected refs again with `--force-with-lease=<ref>:<id seen by ls-remote>` (never bare `--force`); they come back `:forced`. A rejection on that retry signals `push-rejected` again, without a restart.
- **`:progress`**: NIL or a function `(phase done total)`. With it git runs with `--progress`, and each `Phase: NN% (done/total)` line calls it (PHASE without `remote: `, DONE and TOTAL integers). The calls are made from git's captured stderr **after git exits**, on the calling thread: progress is not live yet.

```lisp
(let ((s (stack-rev-git:clone-repository "https://example.org/repo.git" #p"/tmp/repo/")))
  (stack-rev-git:fetch-remote s :prune t)
  (handler-bind ((stack-rev-git:push-rejected
                   (lambda (c) (let ((r (find-restart 'stack-rev:force c))) (when r (invoke-restart r))))))
    (stack-rev-git:push-remote s :refspecs '("main"))))
```

## Tests

```sh
cl-repo test --system revision-backend-git
```

## License

MIT
