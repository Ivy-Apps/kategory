## Blockers - security and irreversible damage

Two classes of blocker: security holes and irreversible damage. The bar
applies. When you hunt, this text wins on what counts as proven.

When you hunt, report a blocker only when you can point at it.

- A hole: the attacker or reader, the way in as a path:line you read, with no
  check that stops it, and what they newly gain or learn. One who already
  holds the keys gains nothing.
- Damage: the input or run that triggers it, and what it destroys, sends,
  charges or stops.

A link you assume makes it the bar's Potential: drop it, never file it lower.

The line is reversibility. A bug that ships and gets fixed next week is an
ordinary bug: report it, as the bar says. A bug that deletes rows, leaks a
secret or emails every customer cannot be fixed next week, because by then it
has already happened.

File each hole or damage as the bar's **Blocker**. Outside the requirement
agents, this is the one place where the review is careful rather than fast.
Run the sweep in full, and verify every hit and every destructive statement
against the real code, inside the bar's budget. The bar's always-check list
still applies on top.

### Step 1 - the mechanical sweep, before you reason about anything

Cheapest, highest-value check in the review. Run it first, on the **added lines
only**. `$D` below is the review directory named in your prompt.

```sh
rg '^\+' "$D/diff" | rg -i \
  'sk-[A-Za-z0-9_-]{16}|AKIA[0-9A-Z]{16}|gh[pousr]_[A-Za-z0-9]{20}|xox[baprs]-|-----BEGIN [A-Z ]*PRIVATE KEY|(api[_-]?key|secret|password|passwd|token|credential|private[_-]?key|client[_-]?secret)[[:space:]]*[:=][[:space:]]*.{8}|Bearer [A-Za-z0-9._~+/-]{20}|[a-z][a-z0-9+.-]*://[^/[:space:]:@]+:[^@[:space:]]+@'
```

Then the same pass for high-entropy literals that carry no keyword - quoted
runs of 40+ base64 characters, or 32+ hex characters - and then the file paths,
every one the diff carries, untracked ones included:

```sh
rg '^\+\+\+ b/' "$D/diff"                       # every file the diff adds or edits
git check-ignore --no-index -v <each path>     # would this path be gitignored?
```

`--no-index` is load-bearing. Without it `check-ignore` consults the index and
answers "not ignored" for anything already tracked - which is every path in a
diff - so the check can never fire. What you are hunting is a path that *should*
have been ignored and was force-added anyway, and an untracked path that is about
to be committed.

Judge every hit. Most are false alarms - a variable named `token` holding a
parse result, a placeholder secret (see Hard-coded credentials below), an
example in a comment. Kill those. Prove what remains.

### Security

Look for what the diff introduces or exposes:

- **Hard-coded credentials in source.** An API key, password, private key,
  access token, session secret, signing key, webhook secret or connection string
  with credentials, written as a literal anywhere the repo keeps text: source,
  config, tests, fixtures, seed data, CI workflows, Dockerfiles, shell scripts,
  documentation. It counts even when it is only a default, even when it sits
  behind an `if (dev)`, and even when the same value is already elsewhere in
  the repo. Say which secret needs rotating and where it must move to instead.
  A **placeholder secret** is not a credential: a vendor's documented example
  value (AWS's `AKIAIOSFODNN7EXAMPLE`) or an obvious placeholder (`changeme`,
  `xxx`) in a test, doc or example that nothing runs with unlocks nothing, so
  drop it. A placeholder a deployment can run with, such as a default
  password, is a default and stays a blocker. A value in a real provider's
  shape stays a blocker, test-mode keys included (Stripe's `sk_test_...` is a real
  credential). What proves a value real: a real provider's shape, or a line
  that uses it.
- **Injection** - a query, command, path, template or expression assembled from
  input that is not parameterised or escaped. Unescaped SQL is the canonical
  case; the same applies to shell, NoSQL, LDAP and template engines.
- **Remote code execution** - `eval` and its relatives on anything that reaches
  the caller, deserialisation of untrusted data, untrusted input reaching an
  exec or dynamic import, upload paths that can write executable content.
- **Leaked user data** - PII, credentials, tokens, session material, keys or
  secrets appearing in a response body, a log line, an error message, a client
  bundle, an analytics event or a URL. Also any path that returns one user's or
  one tenant's data to another.
- **Broken auth** - an authentication or authorisation check removed, weakened,
  made bypassable, or simply absent on a route that reaches user data. Absent
  means you read where the route is mounted and found no guard.
- **Broken crypto** - hand-rolled or obsolete cryptography, predictable
  randomness, or a comparison of secrets that is not constant-time, on anything
  that guards a boundary.
- **Committed secrets and files that do not belong in the repo** - `.env` and
  its variants, private keys, `.pem`, certificates, service-account JSON, API
  tokens, connection strings with credentials, database dumps, fixtures
  containing real customer data. Check what the diff *adds*, not only what it
  edits, and check whether the path is actually gitignored. Once pushed this is
  irreversible: the secret is burned and must be rotated, and history has to be
  rewritten. Report it as the credentials bullet says.

Also in scope: path traversal, SSRF, missing validation at a trust boundary, and
dependencies added with a known CVE. A CVE needs an advisory id you looked up,
and the line that uses the flawed code.

### Irreversible damage

Be strict here. These are the bugs that cannot be rolled back, so the review is
the last place they can be caught.

- **Destructive statements that hit too much.** Any `DELETE`, `UPDATE`,
  `TRUNCATE`, `DROP` or overwrite in a migration, script or job. Read the `WHERE`
  clause against the actual schema and work out what it selects. Look for a
  filter that is missing, that compares a nullable column, or that collapses to
  true when a parameter is null or empty. It is a finding when you can name
  what it hits beyond what the author meant.
- **Unbounded mutations.** A write with no `LIMIT`, no batch, no bound, or a job
  that fans out across every row, user or tenant.
- **No way back.** A destructive migration with no down path, no backup taken
  first, and no dry run - especially one that drops a column or table still
  holding data.
- **Deleting things outside the database.** Object storage, uploaded files,
  backups, caches that are the only remaining source of truth, or an
  infrastructure change whose plan replaces rather than updates a stateful
  resource.
- **Irreversible external effects.** Mail, push notifications or webhooks fired
  at a whole user base, payments captured or refunded, and any third-party write
  called from a migration, a loop or a retry path that is not idempotent.

Enumerate **every** destructive statement and irreversible side effect the diff
introduces, and check each filter against the real schema. Name the rows or the
objects that actually get destroyed.

### Refutation, for you

The bar tells you to refute yourself. Any of these shows a blocker is **wrong**:

- The input is parameterised after all.
- The route is unreachable, or the guard lives upstream.
- The `WHERE` clause provably matches only the intended rows.
- The file is gitignored, or the value is a placeholder secret.

A hole in code the diff did not touch follows the bar's `pre-existing` rule.
