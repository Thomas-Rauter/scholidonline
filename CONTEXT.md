# CONTEXT.md — scholidonline

What scholidonline is, how it relates to scholid, and why it is shaped
the way it is. How to work on it is in `AGENTS.md`. Like `AGENTS.md`,
this file points to the single home of each fact instead of repeating
it.

## What it is

A CRAN package for the online side of scholarly identifiers: check that
they exist, convert them across systems, retrieve metadata, and find
linked identifiers, through the public APIs of the registries that issue
them. The pitch is in `DESCRIPTION`, the supported types are whatever
[`scholidonline_types()`](https://thomas-rauter.github.io/scholidonline/reference/scholidonline_types.md)
returns, the operations and providers per type are whatever
[`scholidonline_capabilities()`](https://thomas-rauter.github.io/scholidonline/reference/scholidonline_capabilities.md)
returns, and the user-facing tour is `vignettes/get_started.Rmd`.

## How it relates to scholid

- **scholid** (same maintainer;
  <https://github.com/Thomas-Rauter/scholid>, locally at `../scholid`)
  handles identifier syntax offline. scholidonline adds everything that
  needs the network. The division of labour is explained to users in
  `vignettes/online_resolution.Rmd`.
- scholidonline imports scholid (see `DESCRIPTION` for the minimum
  version) and calls only its exported functions
  (`grep -rn "scholid::" R/`). A type must exist in scholid before it
  can be added here.
- A fix to identifier syntax belongs in scholid, even when a
  scholidonline user found the bug. It reaches users with the next
  scholid release; the maintainer releases the two packages in turn.

## Why it is shaped this way

- **Syntax first, offline.** Every value goes through scholid before any
  request, so a malformed value costs no request and never reaches a
  service.
- **`NA`, not errors, for what the network can’t answer.** Services go
  down, rate-limit, and change their APIs. One failed lookup in a vector
  of thousands must not cost the user the rest, so a failed request
  gives `NA` with a warning, and only invalid arguments abort. `FALSE`
  is kept for a definite answer from the service.
- **Polite by default.** The services are public infrastructure that
  rate-limits and blocks clients. Batching and throttling are on by
  default; the reasons are in `vignettes/batching_and_throttling.Rmd`.
- **One registry.** `.scholidonline_registry_spec` is the single source
  of truth for types, operations and providers. The registry is built
  from it once, when the package is built;
  [`scholidonline_capabilities()`](https://thomas-rauter.github.io/scholidonline/reference/scholidonline_capabilities.md)
  reads it, and the engine dispatches by the function names it derives.
- **`"auto"` by default.** Most users don’t know which service answers a
  question best, so `provider = "auto"` tries the providers the registry
  lists for it, in order, and gives an identifier to the next one only
  if the previous one had no answer for it. “Not found” counts as no
  answer, because services cover different records: the NCBI ID
  converter knows only PMC articles, Crossref only its own DOIs. For
  existence, `FALSE` is an answer and ends the search, so a provider
  that knows only part of the records stays out of the chain, as
  Crossref does for DOIs. Naming a provider is for reproducibility and
  comparison.

## Road to 1.0

Decided by the maintainer on 2026-12-06. scholid and scholidonline both
go to 1.0.0 about a year after their first CRAN release, and 1.0.0
freezes the API:

- **0.3.0**: bug fixes, scholid \>= 0.3.0, one engine and one HTTP
  layer, and a weekly CI run of the live tests.
- **0.4.0** (release candidate): the rest of the cleanup, and the API
  changes below, with the old forms still working but warning.
- **1.0.0** (after scholid 1.0.0): removes the deprecated forms and adds
  a stability policy; nothing else.

API decisions for 1.0:

- `type`, `to` and `provider` match exactly. Partial matches such as
  `type = "d"` warn in 0.4.0 and error in 1.0.0.
- [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
  and
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
  both identify the input with the columns `input` (as given), `id`
  (normalized) and `type`. Announced in 0.4.0, switched in 1.0.0.
- The metadata `url` column is the resolver URL from
  [`scholid::format_scholid()`](https://thomas-rauter.github.io/scholid/reference/format_scholid.html).
- [`id_exists()`](https://thomas-rauter.github.io/scholidonline/reference/id_exists.md)
  means registered and not deleted: deleted or withdrawn records give
  `FALSE`. DOI existence asks the Handle API at doi.org instead of
  following the redirect to the publisher.

## Scope decisions

The scholid types without online support are
`setdiff(scholid::scholid_types(), scholidonline_types())`. None has
been rejected. Each new type adds API surface, so they wait for 1.x
releases and keep the 1.0 cycle about quality. What was known about them
in December 2026:

| Candidate | Service | Note |
|----|----|----|
| ISBN | Open Library | free API |
| ISSN | Crossref journals, OpenAlex sources | free APIs |
| SWHID | Software Heritage | free API |
| RRID | SciCrunch resolver | free API |
| bibcode | ADS | needs a personal API token |
| ARK, ISNI | none | no metadata service found that fits |

Also deferred to 1.x: conversion to OpenAlex IDs from DOI, PMID and
PMCID. The OpenAlex provider exists, and OpenAlex supports lookups by
these keys.

## Status

Current version and release history: `DESCRIPTION` and `NEWS.md`.
