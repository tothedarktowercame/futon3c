# Right-action interaction in Emacs v0

**Standing:** interaction design grounded in the working `right-action.el`
client and inspected Transient examples.  It is not yet a Cascade Live browser
or a semantic-write interface.

**Reference inspected:**
<https://github.com/positron-solutions/transient-showcase>, master revision
`ac2bbe6a6be5f7c8f2251517d50410991db66cfa` (2026-12-17).  Relevant example
families: nested prefixes, infixes, prefix scope in children, transient state
and persistence, visibility predicates, inapt suffixes, information entries,
and dynamically generated layouts.

## 1. Division of responsibility

```text
Hydra       fast selection from a small stable vocabulary
※           terse entry, navigation, and compositional shortcode
Transient   staged query construction and repeatable commands
Hazel       synthesis, checking, typed holes, and returned accounts
Emacs       inspectable buffers, provenance links, diffs, and history
Store       append-only observations, proposals, evidence, and receipts
```

Transient is not the theory and Emacs Lisp does not reimplement Hazel's type
rules.  The client may validate transport shape, but it displays the account
and residuals returned by the pinned backend.

## 2. One interaction sentence

Transient's prefix/infix/suffix model can render the type-theory judgment as an
editable sentence:

```text
subject + question + expected type + projection -> operation
```

Proposed top-level infixes:

| Infix | Type | Example |
|---|---|---|
| subject | `Action | Place | Relation | Revision` | `apollo/newcomer-tour-exchange-example` |
| question | `Module.Question` | `Ostrom.governs` |
| expectation | optional module type | `RecognizedRevisionRight` |
| projection | `account | residuals | causal | holder | history` | `residuals` |
| revision | pinned source revision | Cascade observation/event ID |

Suffixes then mean exactly:

- **Synthesize:** ask what account the selected subject warrants.
- **Check:** check the selected expectation and show typed residuals.
- **Explain:** ask which source fragments support the returned type.
- **Compare:** keep subject/question fixed and compare two revisions.
- **Record proposal:** append a proposed annotation; never alter a fact.
- **Open source:** visit the exact mission, receipt, rule, or evidence record.

## 3. Showcase patterns adopted

### Nested prefixes

Use a top-level `right-action-dispatch`, then nested prefixes for:

```text
Theory question  -> Arthur | Simondon | Cybersyn | Illich | Ostrom | ...
Projection       -> account | residual | causal | holder | revision
Source           -> Cascade Live | mission | evidence | Hazel receipt
```

Nesting communicates a real change of question.  It must not duplicate the
same command under a taxonomy merely because Transient permits nesting.

### Infixes

Infixes hold the current query sentence.  Their values are IDs or registered
types, not unchecked display strings.  Before a suffix calls Hazel, Emacs shows
the fully expanded judgment and source revision.

### Prefix scope in children

The selected subject and revision become prefix scope inherited by theory and
projection sub-prefixes.  A child may narrow that scope; it may not silently
replace it.  The result buffer repeats the effective scope.

### Information entries and dynamic descriptions

Display-only entries should show:

```text
source revision | backend digest | subject | question | last result standing
```

Dynamic descriptions can show current residual counts or selected-holder
names, but must be derived from the returned account rather than guessed from
UI state.

### Inapt, not invisible

If the selected subject lacks the facts required by a module, show the suffix
as inapt with a reason such as `no authority graph` or `no holder evidence`.
Do not hide it: visible absence teaches the model and makes missing data
inspectable.  Visibility predicates remain appropriate only for operations
that are genuinely irrelevant to the selected subject type.

### Dynamic layouts

Hazel or the source contract may advertise applicable modules and projections.
Build the layout from that typed capability list.  Unknown modules remain a
refusal row; they do not become commands through string interpolation.

### Persistence

Transient persistence may retain ergonomic preferences such as the last
projection or group expansion.  It must not persist a semantic fact,
certification, selected current revision, or authorization.  Those are reread
from their authority on every invocation.

## 4. Append-only write boundary

The first interfaces remain read-only.  When proposal writing is added, every
write is a new record:

```edn
{:event/id          uuid
 :event/type        :right-action/proposal
 :subject/id        string
 :question/id       keyword
 :proposed/account  typed-value
 :source/revision   string
 :backend/digest    sha256
 :author/id         string
 :recorded-at       instant
 :supersedes        event-id-or-nil
 :provenance/ids    [id ...]}
```

Store rules:

1. reject duplicate `:event/id`;
2. require exact subject, source revision, backend digest, and author;
3. append corrections with `:supersedes`; never overwrite;
4. keep proposals distinct from observed facts and certifications;
5. return a receipt or an explicit refusal;
6. make replay yield the same history and current projection.

The Transient suffix is complete only after it receives that receipt.  UI
success, buffer insertion, or Hazel type-checking alone is not a semantic-write
acknowledgment.

## 5. Cascade Live browsing from Emacs

The first useful browser is revision-aware and read-only:

```text
Select revision -> select Place/room -> select mission/action
  -> inspect typed accounts -> inspect residuals -> open exact sources
```

Back/forward move between recorded observations, not reconstructed UI states.
Currentness comes from the Cascade Live holder/event binding.  Archived rooms,
merged items, and superseded specifications remain selectable, visibly marked
with their historical standing.

A future `※ c` route can enter this browser, but the route only selects the
surface.  It must not decide currentness, synthesize missing history, or bypass
the source revision displayed by the Transient.

## 6. Incremental build order

1. **Inhabited now:** `M-x right-action-dispatch` runs the pinned synthetic
   `benefitPath` fixture and displays its residuals.
2. Add subject/question/projection infixes over the same fixture.
3. Add a read-only Cascade snapshot selector with explicit stale/refused
   states.
4. Add one nested theory prefix backed by one real Hazel module.
5. Add revision comparison over two append-only observations.
6. Only then add proposal writing and its store receipt.

Each step must remain useful without the next.  No step may claim that the
whole type theory or Cascade browser is implemented.

## 7. Acceptance gates for the next slice

- The expanded judgment and source revision are visible before execution.
- Changing the subject changes the backend result, not only the heading.
- A missing material source produces a visible inapt/refusal reason.
- Reopening the UI rereads semantic state from authority.
- Two revisions can be compared without changing either.
- No read-only command writes a file, ledger entry, or server state.
- A planted duplicate proposal ID is rejected at the future store boundary.
- A correction preserves the prior record and points to it with `supersedes`.

## Boundary

The showcase is an interaction-pattern reference, not a dependency copied into
the repository.  The current client uses installed Transient when present and
retains completion fallback.  This note does not authorize installing the
showcase package, writing Cascade state, or treating UI persistence as evidence.
