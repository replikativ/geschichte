# Git compatibility contract

Geschichte treats compatibility as observable behavior, not merely accepting a
subcommand name. Unsupported options must fail before state changes. This file is
the implementation manifest for scenario replay and future native-Git differential
tests.

## Portable checkout paths

Checkout accepts lossless UTF-8 component names within Geschichte's portable
path model. Internal spaces and Unicode spelling are preserved. Components
containing literal backslashes, embedded separators, NULs or only whitespace,
and reserved administrative names, refuse with
`:geschichte.git.checkout/unsupported-entry-name` before host path normalization.
Some excluded names, such as literal backslashes or whitespace-only names, are
valid in Unix Git repositories; they are unsupported here rather than silently
renamed. Invalid UTF-8 bytes also refuse instead of aliasing replacement text.

Clone/materialization still requires an exclusively owned preparation repository.
With streamed input, a later unsupported name may leave earlier valid entries in
private preparation; no successful checkout should be exposed in that case.

## Current command surface

| Area | Commands | Current faithful subset |
|---|---|---|
| Repository | `init`, `clone` | Muschel virtual mounts and standalone `.geschichte/repo.edn` physical projections; existing-file import, cwd discovery, origin/branch selection, `-n`/`--no-checkout`, HTTP/SSH transport, and direct local path/`file:` clone; no Geschichte bare projection |
| Native import | `ges import-git` | normal, bare, and linked-worktree discovery; loose/packed SHA-1 and SHA-256 objects, packed/loose refs, symbolic HEAD, alternates, useful config, safe in-place opt-in |
| Inspect | `status`, `diff`, `log`, `show`, `ls-files`, `rev-parse`, `merge-base` | common agent forms, short/porcelain-v1 status, two/three-dot revision ranges, history path filtering, name/stat output, commit patches, `log` in Git's order with its filters (messages, people, dates, contents, `--follow`), `REV:path`, and ancestry exit-status checks |
| Stage/commit | `add`, `commit`, `rm`, `mv`, `restore`, `reset`, `clean` | three-tree local workflow, ignores/force-add, tracked `commit -a/-am`, path restore/reset, safe clean force policy |
| Refs | `branch`, `switch`, `checkout`, `tag`, `merge` | branch start points, lightweight tags, fast-forward and two-parent merges; conflicts leave markers in the files and unmerged paths in the index, settled with `add`, `rm`, or `checkout --ours`/`--theirs`, and concluded with `commit`, `merge --continue`, or `merge --abort` |
| Configuration | `config`, `remote` | local values/remotes persist in Datahike; host-global values are layered above them |
| Network | `fetch`, `pull`, `push` | one named remote, all advertised refs, fast-forward-only pull, one branch refspec; push sends only what the advertised refs lack and refuses to discard remote commits without `--force`; successful remote clones retain origin/upstream; fetches transfer only missing objects and move no ref unless its whole history has arrived; transport I/O is injected by the host |
| Workspaces | `worktree list/add/remove/prune` | physical JVM projections and Muschel mounts; named refs, `-b`/`-B`, conservative dirty removal, force removal, stale pruning, and multiple isolated checkouts of the same logical ref |

Global `--no-pager`, `--paginate`, and repeated `-C` are parsed before repository
discovery. Git commands are top-level in `ges`; `ges git ...` is a transition
alias. The native CLI supplies smart HTTP/SSH operations. An embedded sandbox
must inject a permitted transport adapter; the shared command engine never
silently escapes the host's process/network policy.

## Revision language

Implemented:

- `HEAD`, full logical refs, local branch/tag shorthand;
- materialized imported remote refs such as `origin/main`;
- unique logical commit UUID prefixes;
- repeated first/nth parent suffixes: `HEAD~3`, `merge^2`, `HEAD^^`.
- two-dot reachability and diff ranges: `A..B`;
- three-dot symmetric history and merge-base diff ranges: `A...B`;
- omitted range endpoints default to `HEAD`;
- for `log`, several revisions and excluded ones: `A B ^C`.

Next: reflog selectors, peel/type suffixes, topological ordering modes, and path
ambiguity diagnostics matching Git.

## History

`log` walks commits as Git does: next comes the newest of those whose child was
shown, by the committer's date. Options that select commits apply before
`-n`, and there is no other limit. With paths, a merge that took them from one of
its parents is left out together with what its other parents did.

Commits imported from Git, and those pushed to Git, are compared by their Git
trees. Other commits are compared by the files of their snapshots, which takes
longer. Neither loads files into the repository.

Differences from Git:

- Times are shown in UTC, and a day in `--since` or `--until` starts at midnight.
- `--follow` follows renames, but not copies.
- In Lisps, `@@` lines name the last line that starts with a parenthesis. Git
  does so when configured with a `diff.<driver>.xfuncname`.
- `show` of a merge has the diff from the first parent of those files that differ
  from all parents, where Git combines the diffs.
- In a repository imported by an older version, commits are ordered by the
  author's date, as the committer's was not recorded.

## Deliberately incomplete behavior

- A native commit records one time, used for both the author and the committer.
  Of imported commits the native record has the committer and their time as well,
  if they are not the author's.
- Standalone clone creates storage and a physical projection, but remote
  differential scenarios still need deeper fault injection. A newly created
  failed clone is removed atomically; `--no-checkout` preserves a successfully
  published repository without materializing its worktree.
- Local import deliberately rejects shallow/partial repositories, reftable,
  grafts, replace refs, and submodule gitlinks. Packfiles are streamed into
  immutable 4 MiB store-ref chunks; compact primitive indices and a bounded
  depth-first delta frontier avoid retaining the complete pack or unresolved
  object width in memory.
  REF_DELTA bases outside an incoming thin pack are resolved through the
  existing exact-object store, so incremental fetches use the same bounded
  primitive scanner as full clones.
- `ges` applies no filters of `.gitattributes`. Of a repository with Git LFS it checks
  out the pointers, and a large file that it adds is in the history itself. The
  [server](server.md#large-files) does speak Git LFS.
- Pull accepts only explicit fast-forward-only behavior at the command layer.
- `merge`, `checkout`, `switch` and `pull` keep local changes and untracked
  files as Git does, but `cherry-pick` and `rebase` still need a clean worktree.
- While a merge is pending, `checkout` of a branch is refused as Git's `switch`
  is; Git's `checkout` drops the merge.
- Merges do not follow renames, and a file that both sides turned into
  different kinds of file (say one into a symbolic link) stays as ours instead of
  being kept twice. Text over 1 MiB counts as binary.
- For an unmerged path `diff` compares the worktree with our version, as
  `git diff --ours` does; the combined `diff --cc` form is not available, and
  `--stat`, `--numstat` and `--raw` do not list the path as unmerged. Markers are
  always in the `merge` style; `merge.conflictStyle` is not read.
- `cherry-pick` and `rebase` refuse to start or continue on a conflict and leave
  the repository unchanged.
- No annotated/signed tags, rename/copy detection, binary patches, submodules,
  linked-Git administrative files, hooks, signing, attributes, filters, or sparse
  checkout. Detached worktrees are rejected before mutation.
- Reflog, archive, bundle, and parts of the low-level object/index plumbing remain
  incomplete.
- The HTTP server (`geschichte.git.http-backend`) serves clones and fetches over
  Git's protocol versions 0, 1 and 2, shallow and partial ones included; of the
  filters only `sparse:oid` is missing. It is tried with Git, and has worked with
  go-git, libgit2 and JGit. There are no reachability bitmaps: a full clone reads
  all trees, which takes about a minute for the history of Git itself.
- Pushes to it can update branches and tags, also with `--atomic` and `-o`.
  Signed pushes, pushes from shallow clones and other refs, such as notes, are
  refused. Pushed objects are checked for completeness, not with `git fsck`; Git's
  server does not do that by default either. Where a branch is checked out, trees
  with submodules or names that a checkout does not support are refused; other
  branches, and repositories with `core.bare`, take them, but their files cannot be
  read natively.
- Of a history longer than 2,048 new commits, a push records the newest ones as
  native commits; Git clients see all of it.
- Outbound packs copy stored entries as they are, including deltas whose base is
  also sent. No new deltas are computed, so native commits and the bounded push
  still send whole objects.

Hosts that need bounded, explicitly admitted incremental export can use the
opt-in JVM [bounded push API](bounded-push.md). It keeps publication intent and
permissions with the host and refuses unsupported history reconstruction.

## Systematic deepening order

1. Expand the differential scenario harness beyond revision selection to
   normalized status, index, refs, merges, and worktree state.
2. Host-level clone and fuller fetch/pull/push refspec/upstream behavior.
   Clone must create storage and a host projection, so it intentionally does
   not masquerade as an ordinary command against an already-open connection.
3. Conflicts in cherry-pick and rebase, with the unmerged paths that merge has,
   and both next to unrelated local changes.
4. Stash and reflog/history recovery.
5. Plumbing commands only when observed agent/IDE usage requires them.

Every added option needs at least one positive behavior test and one test showing
that the closest unsupported spelling is rejected without changing repository
state.
