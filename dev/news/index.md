# Changelog

## scholidonline 0.3.0

### Bug fixes

- Fixed `type = "auto"`, and
  [`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md)
  without `from`, returning `NA` for bare 8-digit PMIDs whose digits
  pass the ISSN checksum, such as `29456894`. scholid 0.2.0 detected
  these as ISSNs, a type without online support. scholidonline now
  requires scholid 0.3.0, which detects them as PMIDs.

- Fixed vectors of more than 200 identifiers for the NCBI PMC ID
  Converter, which rejects longer requests.
  [`id_exists()`](https://thomas-rauter.github.io/scholidonline/reference/id_exists.md)
  gave `NA` and
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
  no rows for every element, and
  [`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md)
  gave `NA` or, with `provider = "auto"`, fell back to one Europe PMC
  request per element. Requests to NCBI now carry at most 200
  identifiers, or 50 DOIs for DOI to PMID conversion, whose search goes
  in the URL. Requests to arXiv carry at most 100.

- Fixed identifiers containing `%` followed by two hexadecimal digits,
  such as the DOI `10.1000/ABC%20def`, being sent without encoding, so
  that the service looked up a different identifier. Every identifier is
  now percent-encoded in request URLs.

- Fixed a network error, or a response that is not JSON, aborting the
  whole call for requests to NCBI E-utilities, the PMC ID Converter, and
  Europe PMC searches. Such elements now give `NA`, or no rows, with a
  warning, as with the other services. A response that cannot be parsed
  now warns for every service.

- Fixed Europe PMC link and metadata requests, and the NCBI search
  behind DOI to PMID conversion, skipping the throttle.

- Fixed requests without a timeout, so a stalled connection could hang
  the call. A request now fails after 60 seconds and gives `NA` with a
  warning.

- Fixed NCBI requests getting HTTP 429 on fast networks, which gave `NA`
  for every identifier in the request, up to 200. NCBI allows 3 requests
  per second and counts them by when they arrive, so requests sent 0.34
  seconds apart could arrive as 4 within a second. Without an API key,
  NCBI requests are now 0.4 seconds apart.

- Fixed a request that a service turned away with HTTP 429 or 503 giving
  `NA` at once. Such a request is now sent once more, after the wait the
  service asks for in its `Retry-After` header, or 1 second if it
  doesn’t say; if it asks for more than 10 seconds, there is no retry.
  Before, only arXiv requests were retried after HTTP 429, with a
  warning even when the retry succeeded.

- Fixed
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
  aborting in auto mode when one element’s type has no link discovery,
  as in `id_links(c("31452104", "P12345"))`. Such elements now give no
  rows. With an explicit `type`, such as `type = "uniprot"`, it is still
  an error.

- Fixed input that mixes types never being batched, so that a column of
  1,000 PMIDs and 1,000 PMCIDs cost 2,000 requests. Each type’s
  identifiers now go to their service together, in batch requests where
  it accepts them: 10 requests for that column. Mixed input also took a
  different code path from input of one type, with different results:
  [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
  returned a row with `provider = "ncbi"` for PMIDs and PMCIDs that
  don’t exist, such as `99999999`, when they came with other types.

- Fixed `provider = "auto"` falling back to Europe PMC for PMIDs and
  PMCIDs only when they came with identifiers of other types. A single
  identifier, or a vector of one type, was sent to NCBI alone, so when
  NCBI failed, `id_exists("23193287")` gave `NA` while
  `id_exists(c("23193287", "PMC3531190"))` gave `TRUE TRUE`. Now every
  identifier that NCBI has no answer for goes to Europe PMC, and a
  warning comes only if Europe PMC fails too. Conversions now warn in
  that case as well, unless `quiet = TRUE`.

- Fixed
  [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
  leaving the `doi`, `pmid` and `pmcid` columns empty for PMIDs and
  PMCIDs with NCBI, their default provider: `id_metadata("23193287")`
  gave `doi = NA`, and `id_metadata("PMC3531190")` gave `NA` for `doi`
  and `pmid`. They now come from the identifiers NCBI lists for each
  article.

- Fixed
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
  giving no DOI for PMIDs of articles that are not in PubMed Central,
  which is most of PubMed, while
  [`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md)
  found it. NCBI now links each PMID to its DOI, and to its PMCID if it
  has one.

- Fixed
  [`id_exists()`](https://thomas-rauter.github.io/scholidonline/reference/id_exists.md)
  giving `FALSE` for BioProject, SRA, GEO and assembly accessions when
  NCBI failed to answer, for example after too many requests (HTTP 429).
  It now gives `NA`, with a warning unless `quiet = TRUE`.

- Fixed
  [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
  aborting the whole call when the Crossref or doi.org record of a DOI
  has an empty title or journal field, as bioRxiv preprints such as
  `10.1101/2020.03.22.002386` have. Such a field now gives `NA`.

- Fixed
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
  for DOIs listing every identifier that Crossref relates to the work,
  such as its references and reviews, and calling each one a DOI, URLs
  and arXiv IDs included. It now lists only other instances of the same
  work, such as its preprint, another version, or a translation, each
  with its type: `doi`, `arxiv`, `pmid`, or `pmcid`. The documentation
  no longer promises the PMID and PMCID of a DOI, which Crossref doesn’t
  record;
  [`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md)
  finds them.

- Fixed arXiv lookups of more than 10 identifiers. The arXiv API
  returned 10 records per request unless asked for more, so
  [`id_exists()`](https://thomas-rauter.github.io/scholidonline/reference/id_exists.md)
  gave `FALSE`,
  [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
  an empty row, and
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
  no rows for the identifiers it left out.

- Fixed `id_metadata(character())` failing with “arguments imply
  differing number of rows” instead of returning a data frame without
  rows, as the other functions do for empty input. When no element of
  `x` was a usable identifier,
  [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
  also returned every column, whatever `fields` asked for.

- Fixed
  [`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md)
  without `to` converting to arXiv IDs, the first type in
  [`scholidonline_types()`](https://thomas-rauter.github.io/scholidonline/reference/scholidonline_types.md),
  which gave `NA` for every identifier that wasn’t one already. `to` is
  now required, and leaving it out, or passing `to = NULL`, is an error.

- Fixed NCBI and Europe PMC requests printing a message such as “Waiting
  0.34 seconds before NCBI request.” each time the throttle made them
  wait, hundreds of lines for a long call. As for arXiv, these messages
  now appear only with
  `options(scholidonline.rate_limit.verbose = TRUE)`.

- Fixed
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md)
  keeping the row names its rows had before self-links were removed,
  such as `2` and `21`, which showed as an extra column when the result
  was printed with
  [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html). Its rows
  are now numbered from 1.

### New features

- Added `from = "auto"` to
  [`id_convert()`](https://thomas-rauter.github.io/scholidonline/reference/id_convert.md).
  It infers the source type like `from = NULL`, matching `type = "auto"`
  in
  [`id_exists()`](https://thomas-rauter.github.io/scholidonline/reference/id_exists.md),
  [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md),
  and
  [`id_links()`](https://thomas-rauter.github.io/scholidonline/reference/id_links.md).

- Accepted each type’s resolver URL and CURIE as input, which scholid
  0.3.0 reads. Forms that gave `NA` before include PubMed and PMC URLs,
  such as `https://pubmed.ncbi.nlm.nih.gov/31452104/`, and CURIEs such
  as `pubmed:31452104`, `pmc:PMC6784763`, and `openalex:W2741809807`.
  With `type = "arxiv"`, arXiv DOIs such as `10.48550/arXiv.2101.00001`
  are accepted too. The definitions vignette of scholid lists the forms
  of each type.

- Added a User-Agent to every request, such as
  `scholidonline/0.3.0 (+https://thomas-rauter.github.io/scholidonline/)`,
  so that the services can tell which client sends them requests.

- Added `options(scholidonline.email)`, a contact address that requests
  to NCBI and Crossref carry, as these services ask. Crossref serves
  requests with an address from its polite pool, which has higher rate
  limits. No other service receives it.

- Added support for NCBI API keys, from
  `options(scholidonline.ncbi.api_key)` or else the `ENTREZ_KEY`
  environment variable, which rentrez reads too. With a key, NCBI allows
  10 requests per second instead of 3, and the NCBI throttle waits 0.11
  seconds between requests instead of 0.4.

- Named the package as `tool` in every request to NCBI, as NCBI asks
  applications to do.

- Looked up each distinct identifier once per call. An identifier that
  appears more than once in `x`, also in different forms such as
  `pubmed:23193287` and `23193287`, costs one lookup.

- Added doi.org as a second source of DOI metadata. With
  `provider = "auto"`,
  [`id_metadata()`](https://thomas-rauter.github.io/scholidonline/reference/id_metadata.md)
  asks doi.org for DOIs that Crossref has no record of, such as DataCite
  DOIs from Zenodo and arXiv (`10.48550/arXiv.2101.00001`), which gave
  an empty row before.

- Added the `auto_providers` column to
  [`scholidonline_capabilities()`](https://thomas-rauter.github.io/scholidonline/reference/scholidonline_capabilities.md):
  the providers that `provider = "auto"` tries, in order.

### Internal improvements

- Sped up reading the input by normalizing each type’s identifiers
  together instead of one at a time. Preparing 9,000 identifiers now
  takes about 0.1 seconds instead of 5.

### Dependencies

- Raised the minimum R version to 4.1.0, which current httr2 releases
  need, and required scholid \>= 0.3.0, httr2 \>= 1.0.0, and rlang \>=
  1.0.0.

## scholidonline 0.2.0

CRAN release: 2026-06-14

- Added OpenAlex support for existence checks, metadata, linked
  identifiers, and conversion to DOI and PMID for work records.
- Added ROR support for organization existence checks and metadata.
- Added NCBI accession support for GEO, BioProject, RefSeq, SRA, and
  genome assembly existence checks and metadata via Entrez ESummary.
- Added UniProt support for protein accession existence checks and
  metadata.
- Introduced shared NCBI accession helpers for generic Entrez ESummary
  querying, record resolution, and harmonized metadata frames.
- Refactored internal provider infrastructure: shared HTTP helpers,
  unified rate limiters, registry reader helpers, shared `id_*()` input
  preparation, arXiv scalar-to-batch delegation, and consolidated engine
  provider resolution.

## scholidonline 0.1.1

CRAN release: 2026-05-14

- Added provider-level batching for selected arXiv and NCBI operations
  to reduce unnecessary live-service requests while preserving existing
  public return shapes.
- Added batched NCBI support for PMID, PMCID, and DOI metadata,
  linked-identifier lookup, existence checks, and supported identifier
  conversions.
- Moved batch execution into the unary and binary dispatch engines so
  batching is handled consistently through internal dispatchers rather
  than exported API functions.
- Added package-managed throttling for arXiv, NCBI, and Europe PMC
  requests, with user-configurable rate-limit options.
- Added a provider-etiquette vignette documenting batching, throttling,
  live-service behavior, and relevant user options.

## scholidonline 0.1.0

CRAN release: 2026-04-07

Initial release.
