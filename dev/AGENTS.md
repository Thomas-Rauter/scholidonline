# AGENTS.md — scholidonline

Instructions for AI coding agents working in this repository. Read this
file first. Before your first change in a session, also read
`CONTEXT.md` (what the package is, how it relates to scholid, and why it
is shaped this way).

**Rule zero: point, don’t copy.** Every fact in this repo has exactly
one home. When you need a fact, follow the pointer. When you document
something, write it in its home and link to it from elsewhere. Never
restate the type list, the providers, function signatures, or option
names in this file, in `CONTEXT.md`, or in new docs. If a pointer here
is stale, fix the pointer.

**Rule one: never stage, commit, or push.** No `git add`, `git commit`
or `git push`, even if a task seems to call for it; the maintainer does
all of that. Instead, finish every task that changed files with a
proposed commit message (format under “Git and releases”).

## Where knowledge lives

| Question | Home |
|----|----|
| Which types, operations, providers and default providers exist | `.scholidonline_registry_spec` in `R/registry.R`; [`scholidonline_types()`](https://thomas-rauter.github.io/scholidonline/reference/scholidonline_types.md) and [`scholidonline_capabilities()`](https://thomas-rauter.github.io/scholidonline/reference/scholidonline_capabilities.md) at runtime |
| Identifier syntax: validation, normalization, type detection | the scholid package (`../scholid`, with its own `AGENTS.md`) |
| Exported API, arguments, return shapes, NA contracts | roxygen blocks in `R/*.R` (rendered to `man/`) |
| User workflows, provider selection, scope | `vignettes/get_started.Rmd` |
| Batching, throttling, and the package’s options | `vignettes/batching_and_throttling.Rmd` |
| Structural versus registry validity | `vignettes/online_resolution.Rmd` |
| Package pitch, dependencies, R floor, version | `DESCRIPTION` |
| Change history | `NEWS.md`, `git log` |
| Expected behaviour, offline (mocked) and live | `tests/testthat/` |
| CI (R CMD check matrix, coverage, pkgdown, weekly live tests) | `.github/workflows/` |
| Scope, rationale, decisions made for 1.0 | `CONTEXT.md` |

## How the code fits together

The exported
[`id_exists()`](https://thomas-rauter.github.io/scholidonline/reference/id_exists.md),
[`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
and
[`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
(one identifier in, one answer out) and
[`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md)
(identifier and target type in) validate their arguments and then call
`.scholidonline_prepare_inputs()` (`R/input_validation.R`). It detects
types with scholid when the type is `"auto"`, normalizes each type’s
values with
[`scholid::normalize_scholid()`](https://thomas-rauter.github.io/scholid/reference/normalize_scholid.html),
and marks which elements are usable. The usable ones go to the engine,
`.scholidonline_run()` in `R/engine.R`, through
`.scholidonline_run_unary()` or, for
[`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md),
`.scholidonline_run_binary()`.

The engine keeps one copy of each distinct identifier and groups the
copies by type. For each type it looks the operation up in
`.scholidonline_registry()`, which `R/registry.R` builds once from
`.scholidonline_registry_spec`, and dispatches by **name**: the registry
derives a dispatcher name such as `.exists_doi` from the operation and
type, and `.scholidonline_get_dispatcher()` (`R/engine_helpers.R`) finds
it with [`get0()`](https://rdrr.io/r/base/exists.html). If a function
named `<dispatcher>_batch` exists, the engine calls it once with the
type’s whole group; otherwise, or if it returns `NULL` for the provider,
it calls the dispatcher once per identifier. With `provider = "auto"` it
does this for each provider in the registry’s `auto` list for the
operation, in order, giving each the identifiers the previous ones had
no answer for (`NA`, or a data frame without rows); all but the last run
with `quiet = TRUE`. Then it copies each result back to every element it
belongs to.

Dispatchers (`R/dispatchers_*.R`) get one named provider, never
`"auto"`, and call provider functions (`R/providers_*.R`, helpers in
`R/provider_*_helpers.R`) named `.<operation>_<type>_<provider>`, such
as `.exists_doi_crossref` (a `.` in a provider name becomes `_`, as in
`.exists_doi_doi_org`). Providers build URLs with
`.scholidonline_url()`, which percent-encodes every identifier, and send
every request through the HTTP layer in `R/http_helpers.R`. Its
`.scholidonline_http_perform()` adds the query parameters the service
asks clients to send (`.scholidonline_service_query()`: NCBI’s tool
name, and the contact email and NCBI API key that the user’s options
give), waits if the service has a throttle in `R/rate_limit.R`, gives
the request the package’s User-Agent and a timeout, sends a request that
the service turns away with HTTP 429 or 503 once more after the wait the
service asks for, and turns a failed request into `NULL`. Batch
providers split long inputs with `.scholidonline_in_chunks()`. The layer
reaches httr2 only through the thin wrappers in `R/http-wrappers.R`.
Consequences:

- A dispatcher’s name is its registration, and each provider the
  registry lists needs a provider function of that name.
  `test-registry-offline.R` checks both ways that the registry and these
  functions agree, so a renamed, missing or unregistered one fails
  there, not at run time.
- An element’s result must not depend on what else is in the vector.
  `test-engine-offline.R` checks that for every registry entry with fake
  dispatchers, and `test-mixed_input-offline.R` through the exported
  functions against fake services.
- Adding a `<dispatcher>_batch` function makes it the path for every
  identifier of that type, single ones included.
- A provider that has no answer must give `NA` or no rows, not `FALSE`
  or a placeholder row, so that `"auto"` asks the next one.
  `test-auto_fallback-offline.R` checks the chains through the exported
  functions.
- A request sent any other way misses the throttle, the service’s query
  parameters, the User-Agent and the timeout.
  `test-http_helpers-offline.R` sends a request for every provider and
  operation in the registry and checks all four.
- A mocked HTTP 429 or 503 is sent once more, after the HTTP layer reads
  its `Retry-After` header and waits. Offline tests that fake responses
  also replace `.scholidonline_resp_header()` and
  `.scholidonline_http_retry_sleep()`, or call `local_no_throttle()`
  (`tests/testthat/helpers.R`), which replaces the wait.
- `R/http-wrappers.R` is the only file that calls httr2, and the offline
  tests mock its functions. Code that calls httr2 anywhere else can’t be
  mocked that way, and its offline tests fail at the network guard (see
  “Invariants”).

Whoever changes this structure updates this section in the same change.

## Commands

Run from the package root. Locally, `.Rprofile` activates renv
(untracked); don’t modify renv state unless asked.

``` r

devtools::load_all()
devtools::document()               # after any roxygen change; rewrites man/, NAMESPACE
devtools::test()                   # offline tests only; or devtools::test(filter = "id_exists")
Sys.setenv(RUN_LIVE_TESTS = "true"); devtools::test()   # also the live tests
devtools::check()                  # target: 0 errors, 0 warnings, 0 notes
devtools::build_readme()           # after editing README.Rmd
spelling::spell_check_package()    # accepted new words go in inst/WORDLIST
urlchecker::url_check()            # after adding or changing URLs
```

Live tests query the real services. Run the ones you touched when you
change a provider and have network access, and say in your reply whether
you ran them. `filter = "-online$"` selects all of them (a bare
`"online"` also matches `scholidonline`). CI runs them on a schedule
(`.github/workflows/live-tests.yaml`).

## Invariants

- Imports are scholid, httr2 and rlang. Never add a package to
  `Imports`; propose it to the maintainer instead.
- Stay compatible with the R floor in `DESCRIPTION`: no base functions
  newer than that version. For example, base `%||%` needs R 4.4; use
  rlang’s, which `NAMESPACE` imports.
- Identifier syntax belongs to scholid. Decide whether user input is a
  valid identifier, and normalize it, only with scholid’s exported
  functions; never with regexes of your own. Parsing identifiers out of
  service responses is this package’s job.
- Keep the return contracts in each exported function’s roxygen
  `@return`: one element or row per input, in input order. In
  [`id_exists()`](https://thomas-rauter.github.io/scholidonline/reference/id_exists.md),
  `FALSE` means the service says the record doesn’t exist; `NA` means
  unknown (unusable input, unsupported operation, failed request).
- A failed request (HTTP error, timeout, unparseable response) never
  aborts the call. It gives `NA` and a warning, unless `quiet = TRUE`.
  Invalid arguments abort.
- Be polite to the services: batch where a service accepts several
  identifiers per request, in chunks no larger than it allows
  (`.scholidonline_max_ids`), and send every request through
  `.scholidonline_http_perform()`, which applies the service’s throttle
  from `R/rate_limit.R`.
- Offline tests never touch the network.
  `tests/testthat/setup-network-guard.R` turns every request a test
  doesn’t mock into an error and a warning that name the URL. Tests that
  need the network go in files ending in `-online.R` and start with
  `skip_if_no_internet_for_live_tests()` (`tests/testthat/helpers.R`),
  which lets that test, and only that test, send requests. A fixture
  function that calls it passes `env = parent.frame()`.
- Never loosen or delete a test of exported behaviour to make a change
  pass; stop and ask. Tests of an internal function may go when a
  refactor removes that function, if a test of exported behaviour still
  covers what they checked.

## Code style

Match the surrounding code; `R/input_validation.R` is a good reference.

- 2-space indent in function bodies. Function definitions list their
  arguments one per line, indented 4 spaces, with `) {` on its own line.
  Multi-line calls have one argument per line.
- Keep lines at 80 characters or fewer.
- Files are sectioned with `# Level 1 function ... ----` (called by
  exported functions) and `# Level 2 ...` (called by level 1) headers.
- Internals are dot-prefixed: `.scholidonline_*` for shared helpers,
  `.<operation>_<type>` for dispatchers,
  `.<operation>_<type>_<provider>` for providers, each with a `_batch`
  variant where one exists.
- Every function has a roxygen block; internals use `@noRd`.
- Signal conditions with
  [`rlang::abort()`](https://rlang.r-lib.org/reference/abort.html),
  [`rlang::warn()`](https://rlang.r-lib.org/reference/abort.html) and
  [`rlang::inform()`](https://rlang.r-lib.org/reference/abort.html) in
  new code.
- Tests call `testthat::` explicitly, mock with
  [`testthat::local_mocked_bindings()`](https://testthat.r-lib.org/reference/local_mocked_bindings.html),
  and live in `test-<area>-offline.R` or `test-<area>-online.R`.
- A helper function that sets mocks for the test calling it takes
  `env = parent.frame()` and passes `.env = env` to
  `local_mocked_bindings()`. Without that, the mocks end when the helper
  returns.

## Recipes

### Add a type or a provider

The type must already exist in scholid; if it doesn’t, tell the
maintainer. Check `CONTEXT.md` for types that were already considered.
Commit `ccb8d85` (UniProt) is a reference implementation
(`git show --stat ccb8d85`). Touch, in order:

1.  The type’s entry in `.scholidonline_registry_spec` (`R/registry.R`):
    its operations and their providers, the default first.
2.  The dispatchers in `R/dispatchers_*.R`, and the provider functions
    in `R/providers_<provider>.R` with their helpers in
    `R/provider_<provider>_helpers.R`. A new service also needs its base
    URL in `.scholidonline_endpoint` and its name in
    `.scholidonline_service_labels` (`R/http_helpers.R`), its host in
    the request test in `test-http_helpers-offline.R`, and, if it
    publishes a rate limit, a throttle in `R/rate_limit.R`.
3.  Offline tests for the providers and dispatchers with mocked
    responses copied from real ones, a live test, and the expected
    values in `test-scholidonline_capabilities-offline.R`.
4.  The places that name types: the `Description` field in
    `DESCRIPTION`, the Scope list in `README.Rmd` (then
    `devtools::build_readme()`), and “Scope of scholidonline” in
    `vignettes/get_started.Rmd`. Don’t write the number of types
    anywhere; it goes stale.
5.  `inst/WORDLIST`, then a `NEWS.md` entry.

### Fix a bug

Write a failing regression test first, with the mocked response copied
from the real service, then fix. If the cause is in identifier syntax,
the fix belongs in scholid: tell the maintainer instead of working
around it here. If the fix changes results for existing inputs, add a
`NEWS.md` entry.

## Versioning and NEWS

These are the maintainer’s cross-package rules, shared with scholid.

- Semantic versioning, also before 1.0: PATCH = bug fixes only; MINOR =
  new features, including new types or providers, or user-visible
  behaviour changes; MAJOR = breaking changes.
- Don’t change `Version:` in `DESCRIPTION` unless asked.
- `NEWS.md`: user-visible changes only, past tense, each bullet starts
  with a verb, grouped by kind of change (`## Bug fixes`,
  `## New features`, …), formatted like the top entries. Never edit the
  entries of a released version (one with a `v<version>` git tag); the
  older ones keep their old format. If the top section is already
  released, start a `# scholidonline (development version)` section
  above it.

## Git and releases

- Never stage, commit, or push (rule one). Read-only commands such as
  `git status`, `git diff`, `git log` and `git show` are fine.
- Proposed commit message, given in a fenced code block at the end of
  your final reply:
  - Header: imperative, at most 72 characters, no trailing period, in
    the style of `git log` (“Add …”, “Fix …”).
  - A blank line, then a body wrapped at 72 characters that explains
    what changed and why (see `git show 54a053e`).
- Never rewrite history (amend, rebase, reset) or delete branches or
  tags.
- Version bumps, tags, GitHub releases and CRAN submissions are
  maintainer-only.

## Hands off

- Generated: `man/` and `NAMESPACE` (edit roxygen instead), `README.md`
  (edit `README.Rmd`), `docs/` (pkgdown output, untracked, built by CI).
- Maintainer-only: `tarball_storage/`, `.release.txt`, `dev/` (local
  scratch, untracked, may not exist).
- `../scholid` is a separate repository. Don’t edit it from here.
- The maintainer sometimes keeps the working tree read-only. If a write
  fails with a permission error, stop and ask; don’t `chmod`.

## Definition of done

- `devtools::document()` produces no unintended diff.
- `devtools::test()` passes and `devtools::check()` is clean.
- New words pass the spell check.
- Every changed fact is updated in its home (see the first table), not
  duplicated here or in `CONTEXT.md`.
- Nothing is staged or committed, and your reply ends with the proposed
  commit message (rule one).
