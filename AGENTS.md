# Kairos: project memory

Immutable, time-traveling EAV database with a Datalog query engine,
pure Common Lisp (SBCL). Repo: github.com/parenworks/kairos, pushed
via the `github-parenworks` SSH alias. Owner: Glenn. AGPL-3.0.

## Working conventions (agreed 2026-12-12)

- **Commit directly to main. No PRs.** Commit each stage only after
  its tests pass and the change is proven.
- **Writing style, applies everywhere (prose, docs, comments, commit
  messages, chat):** NO em-dashes and NO double hyphens. Use single
  hyphens. Em-dashes and double hyphens appear ONLY inside literal
  CLI flags and code examples where the syntax requires them.
- Full roadmap and sequencing lives in TODO.org, including Phase 12.
  The north-star application is a gilt-style TUI project management
  app built on kairos.

## Build / test (verified commands)

- Load: `sbcl --non-interactive --eval '(push #p"~/SourceCode/kairos/" asdf:*central-registry*)' --eval '(ql:quickload :kairos)'`
- Full test suite: load `:kairos/tests` then `(fiveam:run! :kairos)`.
  1,104 checks after the transaction time work; keep README.org and
  TODO.org updated when it changes.
- Run `python3 tools/crash-check.py` after WAL, recovery or rotation
  changes. It uses disposable child processes, not real power loss.
- V3 snapshots require the timestamp-aware reader. WAL frames remain v2.
  Preserve legacy read coverage and use fresh restore destinations.
- A quick API smoke test pattern lives in the conversation history:
  connect with `:schema`, transact, query with `:in (:as-of N)`.

## Hard-won lessons

- **The public API package shadows transactor symbols.** When
  re-exporting anything from kairos/transactor through kairos/api,
  add it to the `:shadow` list in packages.lisp, define a forwarding
  defun in api.lisp, AND add `:shadowing-import-from` entries in
  BOTH kairos/tests/api and kairos/tests/e2e (they use both
  packages; export collisions raise NAME-CONFLICT at load time).
- **Verify paren balance with a depth-counting script before
  compiling** appended test code (a missing close paren in one test
  swallowed every test after it; the reader reported "end of file"
  three tests downstream). The script must track strings across
  lines, not per line.
- **api-level Q view options are handled in the Q macro** (split-view-
  options), not in the parser: the view keyword/value pairs in :in
  are extracted at macroexpansion and the peer basis is wrapped in
  db-as-of / db-since / db-history before execute-query. Unknown :in
  keywords error at macroexpansion. Keep it that way: silent wrong
  answers are the worst failure mode a database can have.

## State as of 2026-12-12

- P0 API correctness fixes landed (commit 1d6c750, rewritten to
  61c4f28 after the vorg.db history purge): time travel in Q,
  WITH-TRANSACTION peer sync, exported tx helpers, README fixes.
- .vorg.db (a personal SQLite org-mode database, accidentally
  committed in a "Documentation update") was untracked AND history-
  rewritten away with git filter-branch. GitHub still has it until
  the rewritten history is force-pushed.
- See Phase 12 in TODO.org for current reliability work.
- Group commit landed (P1): see TODO.org. 746 checks green. The
  group path also fixed a latent stale-view bug (the transactor db
  slot now republishes per transaction under both paths).

## Known constraint: bordeaux-threads has no condition broadcast

The installed bordeaux-threads (v0.9.4) condition variables offer
only CONDITION-NOTIFY (wake one) and CONDITION-WAIT. Group commit
uses one condition variable per submission. Completion wakes the
specific waiter; leader handoff wakes a queued submitter.

Avoid designs that NEED wake-all semantics (worker shutdown, global
invalidation) or use wake-chaining / generation counters carefully.
Escape hatch: SBCL's native sb-thread HAS condition-broadcast, and
kairos already depends on SBCL in the storage layer (sb-posix fsync),
so swapping the concurrency layer is a contained refactor if it ever
becomes necessary.

## The NREVERSE trap (found via the P3 stats fold, 2026-12-12)

APPLY-TRANSACTION ends with (let ((all (nreverse all-datoms))) ...):
NREVERSE REUSES THE LIST CELLS, so the original all-datoms binding is
UNDEFINED afterwards (in practice it degenerates to a one-element
tail). The index bulk-inserts always used ALL (correct); the P3 stats
fold first used ALL-DATOMS and silently lost every datom but the last
of each transaction. Symptom signature: per-batch aggregation that
keeps only the final element = check for an NREVERSE'd list being
read through its original binding. Never read a list after passing it
to NREVERSE; use REVERSE (copying) or read the reversed binding only.

## FLET vs LABELS (found via the Pull API, 2026-12-12)

A FLET binding calling a sibling FLET binding (attr-value-one
calling attr-values) compiles the inner call as a GLOBAL function
reference: undefined at runtime, while the source reads perfectly
and the reader-side structure inspection agrees. Chased ghosts
through stale-FASL theories, cache purges, and reader probes for an
hour. When a local helper calls another local helper: LABELS.
Symptom signature: "undefined function" for a name that IS a local
binding, called only from inside a sibling.

Also: TOKENIZE-STRING classified with the downcased char but
collected (subseq s ...) of the ORIGINAL string: words stored
capitalized while searches tokenize lowercase. Classification and
collection must use the same string.
