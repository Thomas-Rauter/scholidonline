# scholidonline (development version)

## Bug fixes

- Fixed `type = "auto"`, and `id_convert()` without `from`, returning `NA`
  for bare 8-digit PMIDs whose digits pass the ISSN checksum, such as
  `29456894`. scholid 0.2.0 detected these as ISSNs, a type without online
  support. scholidonline now requires scholid 0.3.0, which detects them as
  PMIDs.

## New features

- Added `from = "auto"` to `id_convert()`. It infers the source type like
  `from = NULL`, matching `type = "auto"` in `id_exists()`, `id_metadata()`,
  and `id_links()`.

- Accepted each type's resolver URL and CURIE as input, which scholid 0.3.0
  reads. Forms that gave `NA` before include PubMed and PMC URLs, such as
  `https://pubmed.ncbi.nlm.nih.gov/31452104/`, and CURIEs such as
  `pubmed:31452104`, `pmc:PMC6784763`, and `openalex:W2741809807`. With
  `type = "arxiv"`, arXiv DOIs such as `10.48550/arXiv.2101.00001` are
  accepted too. The definitions vignette of scholid lists the forms of each
  type.

## Dependencies

- Raised the minimum R version to 4.1.0, which current httr2 releases
  need, and required scholid >= 0.3.0, httr2 >= 1.0.0, and rlang >= 1.0.0.

scholidonline 0.2.0
===========

* Added OpenAlex support for existence checks, metadata, linked identifiers,
  and conversion to DOI and PMID for work records.
* Added ROR support for organization existence checks and metadata.
* Added NCBI accession support for GEO, BioProject, RefSeq, SRA, and genome
  assembly existence checks and metadata via Entrez ESummary.
* Added UniProt support for protein accession existence checks and metadata.
* Introduced shared NCBI accession helpers for generic Entrez ESummary
  querying, record resolution, and harmonized metadata frames.
* Refactored internal provider infrastructure: shared HTTP helpers, unified
  rate limiters, registry reader helpers, shared `id_*()` input preparation,
  arXiv scalar-to-batch delegation, and consolidated engine provider
  resolution.

scholidonline 0.1.1
===========

* Added provider-level batching for selected arXiv and NCBI operations to reduce unnecessary live-service requests while preserving existing public return shapes.
* Added batched NCBI support for PMID, PMCID, and DOI metadata, linked-identifier lookup, existence checks, and supported identifier conversions.
* Moved batch execution into the unary and binary dispatch engines so batching is handled consistently through internal dispatchers rather than exported API functions.
* Added package-managed throttling for arXiv, NCBI, and Europe PMC requests, with user-configurable rate-limit options.
* Added a provider-etiquette vignette documenting batching, throttling, live-service behavior, and relevant user options.

scholidonline 0.1.0
===========
Initial release.

