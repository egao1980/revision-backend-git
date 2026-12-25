---
system: revision-backend-git
test-system: revision-backend-git/tests
brief: ../cl-stack/docs/capabilities/revision-backend-git.md
---

# Remotes: clone, fetch, push (egao1980/revision-backend-git#13)

Spec: `tests/remote-test.lisp` (sealed). The symbols are already exported from
`src/package.lisp`; implement them in a new `src/remote.lisp` (add it to the
`.asd` after `worktree`). Version 0.6.0 (new API), README section.

## Locked decisions

Backend-level API in `revision-backend-git` (git refspec syntax is git's).
Lifting into revision-protocol waits until revision-backend-jj has the same
operations (separate issue).

```lisp
(clone-repository url path &key bare branch depth (git *git-program*) env
                                permit-force progress)            ; → git-store
(fetch-remote store &key (remote "origin") refspecs prune progress) ; → list of remote-update
(push-remote store &key (remote "origin") refspecs progress)        ; → list of remote-update
```

- `clone-repository`: `git clone [--bare] [--branch B] [--depth N] -- URL PATH`
  with the fixed environment and options, then `make-git-store PATH :git :env
  :permit-force`. A failed clone (non-empty target, no repository at URL)
  signals `git-command-error`.
- `fetch-remote`: `git fetch --porcelain [--prune] REMOTE REFSPECS…`. REFSPECS
  NIL means the remote's configured refspecs. Lists only the refs git changed
  (an up-to-date fetch → NIL). Unknown remote → `git-command-error`.
- `push-remote`: REFSPECS is a required non-empty list (else `type-error`).
  Before pushing, `git ls-remote REMOTE` records the ids the remote has; then
  `git push --porcelain REMOTE REFSPECS…`. Up-to-date refs are listed too.
- `remote-update` (struct-like value, `remote-update-p`): `remote-update-ref`
  (full ref name: the local ref for fetch, the remote's destination ref for
  push), `remote-update-old` (full id or NIL when the ref did not exist),
  `remote-update-new` (full id or NIL when deleted), `remote-update-status`, one
  of `:new :fast-forward :forced :deleted :up-to-date`. Porcelain flags:
  `*` new, space fast-forward, `+` forced, `t` (tag update) forced, `-`
  deleted, `=` up to date. For push, OLD is the ls-remote id and NEW the full
  id of the source (`rev-parse <src>^{commit}`).
- `push-rejected` (subclass of `revision-protocol:revision-error`): readers
  `push-rejected-remote`, `push-rejected-ref` (full destination ref),
  `push-rejected-reason` (git's text in parentheses, e.g. `"non-fast-forward"`).
  Signalled when any ref is rejected; the remote keeps its refs.
- Restart `revision-protocol:force` on `push-rejected`, offered only when
  `(rev:permit-force-p store dst)` is true for a refspec destination as written
  (`"main"` for refspec `"main"`, `"refs/heads/x"` for `"a:refs/heads/x"`).
  It retries with `--force-with-lease=<ref>:<id seen by ls-remote>` for the
  rejected refs; the forced ref is listed `:forced` with OLD = the seen id.
- `:progress`: NIL or a function `(phase done total)`. With it, git runs with
  `--progress` and every progress line `Phase: NN% (done/total)` on stderr
  calls it; PHASE has no `remote: ` prefix (e.g. `"Receiving objects"`,
  `"Writing objects"`); DONE and TOTAL are integers. Without it, no `--progress`.

## Out of scope (follow-up issues)

- Credentials through secrets-protocol and an auth-failure condition: needs an
  authenticating test remote (HTTP basic) to be testable.
- The same operations in revision-backend-jj; then lift into revision-protocol.

## Expected values

Checked 2026-12-25 in a live image against a throwaway prototype (not
committed): all nine remote-test cases pass with git 2.56.0.
