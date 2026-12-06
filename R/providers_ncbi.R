# NCBI providers for PMIDs and PMCIDs
#
# Each operation has a batch provider, which sends one request per chunk of
# `.scholidonline_max_ids` identifiers. The scalar providers that the
# registry names give the batch provider's answer for one identifier.
#
# PubMed ESummary records list the article's other identifiers in
# `articleids` ("doi", and "pmc" for articles in PMC); PMC ESummary records
# list "pmid" and "doi". The PMC ID Converter knows only articles in PMC.


# id_exists() provider functions -----------------------------------------------


#' NCBI: check whether a PMID exists
#'
#' @param x A single, normalized PMID string.
#' @param ... Passed to `.exists_pmid_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single logical value.
#'
#' @noRd
.exists_pmid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .exists_pmid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: check whether a PMCID exists
#'
#' @param x A single, normalized PMCID string.
#' @param ... Passed to `.exists_pmcid_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single logical value.
#'
#' @noRd
.exists_pmcid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .exists_pmcid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: check whether PMIDs exist in batch requests
#'
#' @param x A character vector of normalized PMID strings.
#' @param ... Passed to NCBI E-utilities.
#' @param quiet Logical.
#'
#' @return A logical vector with one value per input.
#'
#' @noRd
.exists_pmid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .exists_pmid_ncbi_batch,
        ...,
        quiet = quiet
      )
    )
  }

  out <- rep(NA, length(x))

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(out)
  }

  x_valid <- x[valid]

  js <- .scholidonline_esummary_pubmed(
    id = paste(x_valid, collapse = ","),
    ...,
    quiet = quiet
  )

  if (is.null(js) || is.null(js$result)) {
    return(out)
  }

  uids <- character()

  if (!is.null(js$result$uids)) {
    uids <- unlist(
      js$result$uids,
      use.names = FALSE
    )
  }

  out_valid <- rep(NA, length(x_valid))

  for (i in seq_along(x_valid)) {
    xi <- x_valid[[i]]
    rec <- js$result[[xi]]

    if (is.null(rec)) {
      if (length(uids) > 0L && !xi %in% uids) {
        out_valid[[i]] <- FALSE
      }

      next
    }

    if (!is.null(rec[["error"]])) {
      out_valid[[i]] <- FALSE
      next
    }

    uid <- rec[["uid"]] %||% NA_character_

    out_valid[[i]] <- is.character(uid) &&
      length(uid) == 1L &&
      identical(uid, xi)
  }

  out[valid] <- out_valid

  out
}


#' NCBI: check whether PMCIDs exist in batch requests
#'
#' @param x A character vector of normalized PMCID strings.
#' @param ... Passed to PMC ID Converter.
#' @param quiet Logical.
#'
#' @return A logical vector with one value per input.
#'
#' @noRd
.exists_pmcid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .exists_pmcid_ncbi_batch,
        ...,
        quiet = quiet
      )
    )
  }

  out <- rep(NA, length(x))

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(out)
  }

  x_valid <- x[valid]

  js <- .scholidonline_pmc_idconv(
    ids = paste(x_valid, collapse = ","),
    ...,
    quiet = quiet
  )

  if (is.null(js) || is.null(js$records) || length(js$records) < 1L) {
    return(out)
  }

  records <- .ncbi_idconv_match(
    x = x_valid,
    records = js$records,
    from = "pmcid"
  )

  out[valid] <- vapply(
    records,
    function(rec) {
      if (is.null(rec)) {
        return(NA)
      }

      if (identical(rec[["status"]], "error")) {
        return(FALSE)
      }

      !is.na(.ncbi_idconv_value(rec = rec, type = "pmcid"))
    },
    logical(1)
  )

  out
}


# id_links() provider functions ------------------------------------------------


#' NCBI: return identifiers linked to a PMID
#'
#' @param x A single, normalized PMID string.
#' @param ... Passed to `.links_pmid_ncbi_batch()`.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages.
#'
#' @return A data.frame with columns `linked_type`, `linked_value`, `provider`.
#'
#' @noRd
.links_pmid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  out <- .links_pmid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )

  out[setdiff(names(out), "query_id")]
}


#' NCBI: return identifiers linked to a PMCID
#'
#' @param x A single, normalized PMCID string.
#' @param ... Passed to `.links_pmcid_ncbi_batch()`.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages.
#'
#' @return A data.frame with columns `linked_type`, `linked_value`, `provider`.
#'
#' @noRd
.links_pmcid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  out <- .links_pmcid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )

  out[setdiff(names(out), "query_id")]
}


#' NCBI: return identifiers linked to PMIDs in batch requests
#'
#' @description
#' Reads the PMCID and the DOI from the `articleids` of PubMed ESummary
#' records, so that PMIDs of articles that are not in PMC get their DOI too.
#'
#' @param x A character vector of normalized PMID strings.
#' @param ... Unused.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages.
#'
#' @return A data.frame with columns `query_id`, `linked_type`,
#'   `linked_value`, and `provider`.
#'
#' @noRd
.links_pmid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  rlang::check_dots_empty()

  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .links_pmid_ncbi_batch,
        quiet = quiet
      )
    )
  }

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(data.frame())
  }

  x_valid <- x[valid]

  js <- .scholidonline_esummary_pubmed(
    id = paste(x_valid, collapse = ","),
    quiet = quiet
  )

  if (is.null(js) || is.null(js$result)) {
    return(data.frame())
  }

  .ncbi_rbind(
    lapply(
      x_valid,
      function(xi) {
        rec <- js$result[[xi]]

        if (is.null(rec) || !is.null(rec[["error"]])) {
          return(NULL)
        }

        .links_ncbi_rows(
          query_id = xi,
          linked = c(
            pmcid = .ncbi_articleid(ids = rec[["articleids"]], idtype = "pmc"),
            doi = .ncbi_articleid(ids = rec[["articleids"]], idtype = "doi")
          )
        )
      }
    )
  )
}


#' NCBI: return identifiers linked to PMCIDs in batch requests
#'
#' @description
#' Asks the PMC ID Converter for the PMID and the DOI of each PMCID.
#'
#' @param x A character vector of normalized PMCID strings.
#' @param ... Unused.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages.
#'
#' @return A data.frame with columns `query_id`, `linked_type`,
#'   `linked_value`, and `provider`.
#'
#' @noRd
.links_pmcid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  rlang::check_dots_empty()

  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .links_pmcid_ncbi_batch,
        quiet = quiet
      )
    )
  }

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(data.frame())
  }

  x_valid <- x[valid]

  js <- .scholidonline_pmc_idconv(
    ids = paste(x_valid, collapse = ","),
    quiet = quiet
  )

  if (is.null(js) || is.null(js$records) || length(js$records) < 1L) {
    return(data.frame())
  }

  records <- .ncbi_idconv_match(
    x = x_valid,
    records = js$records,
    from = "pmcid"
  )

  .ncbi_rbind(
    lapply(
      seq_along(x_valid),
      function(i) {
        rec <- records[[i]]

        if (is.null(rec) || identical(rec[["status"]], "error")) {
          return(NULL)
        }

        .links_ncbi_rows(
          query_id = x_valid[[i]],
          linked = c(
            pmid = .ncbi_idconv_value(rec = rec, type = "pmid"),
            doi = .ncbi_idconv_value(rec = rec, type = "doi")
          )
        )
      }
    )
  )
}


# id_metadata() provider functions ---------------------------------------------


#' NCBI: retrieve metadata for a PMID
#'
#' @param x A single, normalized PMID string.
#' @param ... Passed to `.meta_pmid_ncbi_batch()`.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages where
#'   possible.
#'
#' @return A data.frame containing metadata for the PMID.
#'
#' @noRd
.meta_pmid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  out <- .meta_pmid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )

  out[setdiff(names(out), "pmid_key")]
}


#' NCBI: retrieve metadata for a PMCID
#'
#' @param x A single, normalized PMCID string.
#' @param ... Passed to `.meta_pmcid_ncbi_batch()`.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages where
#'   possible.
#'
#' @return A data.frame containing metadata for the PMCID.
#'
#' @noRd
.meta_pmcid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  out <- .meta_pmcid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )

  out[setdiff(names(out), "pmcid_key")]
}


#' NCBI: retrieve metadata for PMIDs in batch requests
#'
#' @description
#' Provider implementation for retrieving metadata for multiple PMIDs with
#' NCBI E-utilities (esummary), one request per chunk of
#' `.scholidonline_max_ids$ncbi` PMIDs.
#'
#' @param x A character vector of normalized PMID strings.
#' @param ... Unused.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages where
#'   possible.
#'
#' @return A data.frame containing metadata rows for resolved PMIDs.
#'
#' @noRd
.meta_pmid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  rlang::check_dots_empty()

  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .meta_pmid_ncbi_batch,
        quiet = quiet
      )
    )
  }

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(data.frame())
  }

  x_valid <- x[valid]

  obj <- .scholidonline_esummary_pubmed(
    id = paste(x_valid, collapse = ","),
    quiet = quiet
  )

  if (is.null(obj) || is.null(obj$result)) {
    return(data.frame())
  }

  .ncbi_rbind(
    lapply(
      x_valid,
      function(xi) {
        rec <- obj$result[[xi]]

        if (is.null(rec) || !is.null(rec[["error"]])) {
          return(NULL)
        }

        data.frame(
          pmid_key = xi,
          .meta_ncbi_row(
            rec = rec,
            pmid = xi,
            pmcid = .ncbi_articleid(ids = rec[["articleids"]], idtype = "pmc"),
            url = paste0("https://pubmed.ncbi.nlm.nih.gov/", xi, "/")
          ),
          stringsAsFactors = FALSE
        )
      }
    )
  )
}


#' NCBI: retrieve metadata for PMCIDs in batch requests
#'
#' @description
#' Provider implementation for retrieving metadata for multiple PMCIDs with
#' NCBI E-utilities (esummary), one request per chunk of
#' `.scholidonline_max_ids$ncbi` PMCIDs.
#'
#' @param x A character vector of normalized PMCID strings.
#' @param ... Unused.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages where
#'   possible.
#'
#' @return A data.frame containing metadata rows for resolved PMCIDs.
#'
#' @noRd
.meta_pmcid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  rlang::check_dots_empty()

  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .meta_pmcid_ncbi_batch,
        quiet = quiet
      )
    )
  }

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(data.frame())
  }

  x_valid <- x[valid]
  keys <- gsub("^PMC", "", x_valid)

  obj <- .scholidonline_esummary_entrez(
    db = "pmc",
    id = paste(keys, collapse = ","),
    quiet = quiet
  )

  if (is.null(obj)) {
    return(data.frame())
  }

  if (is.null(obj$result)) {
    if (!isTRUE(quiet)) {
      rlang::warn("NCBI response could not be parsed as JSON.")
    }
    return(data.frame())
  }

  .ncbi_rbind(
    lapply(
      seq_along(x_valid),
      function(i) {
        rec <- obj$result[[keys[[i]]]]

        if (is.null(rec) || !is.null(rec[["error"]])) {
          return(NULL)
        }

        if (
          !.ncbi_has_text(rec[["title"]]) &&
          !.ncbi_has_text(rec[["source"]]) &&
          !.ncbi_has_text(rec[["pubdate"]])
        ) {
          return(NULL)
        }

        data.frame(
          pmcid_key = x_valid[[i]],
          .meta_ncbi_row(
            rec = rec,
            pmid = .ncbi_articleid(ids = rec[["articleids"]], idtype = "pmid"),
            pmcid = x_valid[[i]],
            url = paste0(
              "https://www.ncbi.nlm.nih.gov/pmc/articles/",
              x_valid[[i]],
              "/"
            )
          ),
          stringsAsFactors = FALSE
        )
      }
    )
  )
}


# id_convert() provider functions ----------------------------------------------


#' NCBI: PMID -> DOI
#'
#' @param x A single PMID string.
#' @param ... Passed to `.convert_pmid_to_doi_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single DOI string or `NA_character_`.
#'
#' @noRd
.convert_pmid_to_doi_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_pmid_to_doi_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: DOI -> PMID
#'
#' @param x A single DOI string.
#' @param ... Passed to `.convert_doi_to_pmid_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single PMID string or `NA_character_`.
#'
#' @noRd
.convert_doi_to_pmid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_doi_to_pmid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: PMCID -> PMID
#'
#' @param x A single PMCID string.
#' @param ... Passed to `.convert_pmcid_to_pmid_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single PMID string or `NA_character_`.
#'
#' @noRd
.convert_pmcid_to_pmid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_pmcid_to_pmid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: PMCID -> DOI
#'
#' @param x A single PMCID string.
#' @param ... Passed to `.convert_pmcid_to_doi_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single DOI string or `NA_character_`.
#'
#' @noRd
.convert_pmcid_to_doi_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_pmcid_to_doi_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: PMID -> PMCID
#'
#' @param x A single PMID string.
#' @param ... Passed to `.convert_pmid_to_pmcid_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single PMCID string or `NA_character_`.
#'
#' @noRd
.convert_pmid_to_pmcid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_pmid_to_pmcid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: DOI -> PMCID
#'
#' @param x A single DOI string.
#' @param ... Passed to `.convert_doi_to_pmcid_ncbi_batch()`.
#' @param quiet Logical.
#'
#' @return A single PMCID string or `NA_character_`.
#'
#' @noRd
.convert_doi_to_pmcid_ncbi <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_doi_to_pmcid_ncbi_batch(
    x = x,
    ...,
    quiet = quiet
  )[[1L]]
}


#' NCBI: PMID -> DOI in batch
#'
#' @param x A character vector of PMID strings.
#' @param ... Passed to NCBI E-utilities.
#' @param quiet Logical.
#'
#' @return A character vector of DOI values.
#'
#' @noRd
.convert_pmid_to_doi_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .convert_pmid_to_doi_ncbi_batch,
        ...,
        quiet = quiet
      )
    )
  }

  out <- rep(NA_character_, length(x))

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(out)
  }

  x_valid <- x[valid]

  js <- .scholidonline_esummary_pubmed(
    id = paste(x_valid, collapse = ","),
    ...,
    quiet = quiet
  )

  if (is.null(js) || is.null(js$result)) {
    return(out)
  }

  out_valid <- rep(NA_character_, length(x_valid))

  for (i in seq_along(x_valid)) {
    rec <- js$result[[x_valid[[i]]]]

    if (is.null(rec) || !is.null(rec[["error"]])) {
      next
    }

    out_valid[[i]] <- .ncbi_articleid(
      ids = rec[["articleids"]],
      idtype = "doi"
    )
  }

  out[valid] <- out_valid

  out
}


#' NCBI: DOI -> PMID in batch
#'
#' @param x A character vector of DOI strings.
#' @param ... Passed to NCBI E-utilities.
#' @param quiet Logical.
#'
#' @return A character vector of PMID values.
#'
#' @noRd
.convert_doi_to_pmid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (length(x) > .scholidonline_max_ids$ncbi_doi_search) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi_doi_search,
        fun = .convert_doi_to_pmid_ncbi_batch,
        ...,
        quiet = quiet
      )
    )
  }

  out <- rep(NA_character_, length(x))

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(out)
  }

  x_valid <- x[valid]
  query_key <- tolower(x_valid)

  terms <- paste0(
    "\"",
    x_valid,
    "\"[DOI]"
  )

  search <- .scholidonline_esearch_entrez(
    db = "pubmed",
    term = paste(terms, collapse = " OR "),
    retmax = length(x_valid),
    ...,
    quiet = quiet
  )

  if (is.null(search)) {
    return(out)
  }

  pmids <- search$esearchresult$idlist

  if (is.null(pmids) || length(pmids) < 1L) {
    return(out)
  }

  pmids <- as.character(pmids)

  js <- .scholidonline_esummary_pubmed(
    id = paste(pmids, collapse = ","),
    ...,
    quiet = quiet
  )

  if (is.null(js) || is.null(js$result)) {
    return(out)
  }

  returned_doi <- rep(NA_character_, length(pmids))

  for (i in seq_along(pmids)) {
    rec <- js$result[[pmids[[i]]]]

    if (is.null(rec) || !is.null(rec[["error"]])) {
      next
    }

    returned_doi[[i]] <- tolower(
      .ncbi_articleid(
        ids = rec[["articleids"]],
        idtype = "doi"
      )
    )
  }

  hit <- match(query_key, returned_doi)
  out[valid] <- pmids[hit]

  out
}


#' NCBI: PMID -> PMCID in batch
#'
#' @param x A character vector of PMID strings.
#' @param ... Passed to PMC ID Converter.
#' @param quiet Logical.
#'
#' @return A character vector of PMCID values.
#'
#' @noRd
.convert_pmid_to_pmcid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_ncbi_idconv_batch(
    x = x,
    from = "pmid",
    to = "pmcid",
    ...,
    quiet = quiet
  )
}


#' NCBI: PMCID -> PMID in batch
#'
#' @param x A character vector of PMCID strings.
#' @param ... Passed to PMC ID Converter.
#' @param quiet Logical.
#'
#' @return A character vector of PMID values.
#'
#' @noRd
.convert_pmcid_to_pmid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_ncbi_idconv_batch(
    x = x,
    from = "pmcid",
    to = "pmid",
    ...,
    quiet = quiet
  )
}


#' NCBI: PMCID -> DOI in batch
#'
#' @param x A character vector of PMCID strings.
#' @param ... Passed to PMC ID Converter.
#' @param quiet Logical.
#'
#' @return A character vector of DOI values.
#'
#' @noRd
.convert_pmcid_to_doi_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_ncbi_idconv_batch(
    x = x,
    from = "pmcid",
    to = "doi",
    ...,
    quiet = quiet
  )
}


#' NCBI: DOI -> PMCID in batch
#'
#' @param x A character vector of DOI strings.
#' @param ... Passed to PMC ID Converter.
#' @param quiet Logical.
#'
#' @return A character vector of PMCID values.
#'
#' @noRd
.convert_doi_to_pmcid_ncbi_batch <- function(
    x,
    ...,
    quiet = FALSE
) {
  .convert_ncbi_idconv_batch(
    x = x,
    from = "doi",
    to = "pmcid",
    ...,
    quiet = quiet
  )
}


#' NCBI ID Converter: batch convert identifiers
#'
#' @description
#' Internal helper for batch conversions through the NCBI PMC ID Converter API.
#'
#' @param x A character vector of normalized identifiers.
#' @param from A single source identifier type string.
#' @param to A single target identifier type string.
#' @param ... Passed to the NCBI ID Converter API.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages.
#'
#' @return A character vector with one value per input.
#'
#' @noRd
.convert_ncbi_idconv_batch <- function(
    x,
    from,
    to,
    ...,
    quiet = FALSE
) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  if (
    !is.character(from) ||
    length(from) != 1L ||
    is.na(from) ||
    !from %in% c("pmid", "pmcid", "doi")
  ) {
    stop(
      "`from` must be one of \"pmid\", \"pmcid\", or \"doi\".",
      call. = FALSE
    )
  }

  if (
    !is.character(to) ||
    length(to) != 1L ||
    is.na(to) ||
    !to %in% c("pmid", "pmcid", "doi")
  ) {
    stop(
      "`to` must be one of \"pmid\", \"pmcid\", or \"doi\".",
      call. = FALSE
    )
  }

  if (length(x) > .scholidonline_max_ids$ncbi) {
    return(
      .scholidonline_in_chunks(
        x = x,
        size = .scholidonline_max_ids$ncbi,
        fun = .convert_ncbi_idconv_batch,
        from = from,
        to = to,
        ...,
        quiet = quiet
      )
    )
  }

  out <- rep(NA_character_, length(x))

  valid <- !is.na(x) & nzchar(x)

  if (!any(valid)) {
    return(out)
  }

  x_valid <- x[valid]

  js <- .scholidonline_pmc_idconv(
    ids = paste(x_valid, collapse = ","),
    ...,
    quiet = quiet
  )

  if (is.null(js) || is.null(js$records) || length(js$records) < 1L) {
    return(out)
  }

  records <- .ncbi_idconv_match(
    x = x_valid,
    records = js$records,
    from = from
  )

  out[valid] <- vapply(
    records,
    function(rec) {
      if (is.null(rec) || identical(rec[["status"]], "error")) {
        return(NA_character_)
      }

      .ncbi_idconv_value(rec = rec, type = to)
    },
    character(1)
  )

  out
}


# Helpers ----------------------------------------------------------------------


#' NCBI ESummary: get one identifier from a record's article IDs
#'
#' @param ids The `articleids` of a PubMed or PMC ESummary record: a list of
#'   `idtype`/`value` pairs, or a data frame with those columns.
#' @param idtype A single article ID type, such as `"doi"`, `"pmc"` (PubMed
#'   records) or `"pmid"` (PMC records).
#'
#' @return A single string, or `NA_character_`.
#'
#' @noRd
.ncbi_articleid <- function(
    ids,
    idtype
) {
  if (is.data.frame(ids)) {
    ids <- split(ids, seq_len(nrow(ids)))
  }

  for (id in ids) {
    if (!is.list(id) || !isTRUE(id[["idtype"]] == idtype)) {
      next
    }

    value <- id[["value"]]

    if (!.ncbi_has_text(value)) {
      return(NA_character_)
    }

    return(as.character(value[[1L]]))
  }

  NA_character_
}


#' NCBI ID Converter: match records to the identifiers requested
#'
#' @description
#' The ID Converter echoes each requested identifier in `requested-id`;
#' records without it are matched by their `from` value. DOIs are matched
#' case-insensitively.
#'
#' @param x A character vector of the identifiers requested.
#' @param records The `records` of an ID Converter response.
#' @param from The type of `x`: `"pmid"`, `"pmcid"` or `"doi"`.
#'
#' @return A list with the matching record, or `NULL`, for each element of
#'   `x`.
#'
#' @noRd
.ncbi_idconv_match <- function(
    x,
    records,
    from
) {
  keys <- vapply(
    records,
    function(rec) {
      key <- rec[["requested-id"]]

      if (!.ncbi_has_text(key)) {
        key <- .ncbi_idconv_value(rec = rec, type = from)
      }

      tolower(as.character(key[[1L]]))
    },
    character(1)
  )

  unname(records[match(tolower(x), keys)])
}


#' NCBI ID Converter: extract typed value from one record
#'
#' @param rec A single NCBI ID Converter record.
#' @param type A single identifier type string.
#'
#' @return A single character value, or `NA_character_`. PMIDs, which the
#'   service gives as numbers, come back as strings.
#'
#' @noRd
.ncbi_idconv_value <- function(
    rec,
    type
) {
  value <- if (type %in% c("pmid", "pmcid", "doi")) rec[[type]]

  if (!.ncbi_has_text(value)) {
    return(NA_character_)
  }

  value <- value[[1L]]

  if (is.numeric(value)) {
    return(format(value, scientific = FALSE, trim = TRUE))
  }

  as.character(value)
}


#' NCBI: does a record field hold a non-empty value?
#'
#' @param value A record field, possibly `NULL`.
#'
#' @return A single logical value.
#'
#' @noRd
.ncbi_has_text <- function(value) {
  length(value) >= 1L &&
    !is.na(value[[1L]]) &&
    nzchar(as.character(value[[1L]]))
}


#' NCBI ESummary: build one metadata row
#'
#' @param rec A PubMed or PMC ESummary record.
#' @param pmid,pmcid The record's PMID and PMCID, or `NA_character_`.
#' @param url The record's URL.
#'
#' @return A one-row data.frame with the metadata columns.
#'
#' @noRd
.meta_ncbi_row <- function(
    rec,
    pmid,
    pmcid,
    url
) {
  data.frame(
    title = rec[["title"]] %||% NA_character_,
    year = .ncbi_accession_year_from_value(rec[["pubdate"]]),
    container = rec[["source"]] %||% NA_character_,
    doi = .ncbi_articleid(ids = rec[["articleids"]], idtype = "doi"),
    pmid = pmid,
    pmcid = pmcid,
    url = url,
    provider = "ncbi",
    stringsAsFactors = FALSE
  )
}


#' NCBI: build link rows for one identifier
#'
#' @param query_id The identifier the links belong to.
#' @param linked A named character vector of linked identifiers, named by
#'   type; missing and empty ones are dropped.
#'
#' @return A data.frame with columns `query_id`, `linked_type`,
#'   `linked_value` and `provider`, or `NULL` if no link is left.
#'
#' @noRd
.links_ncbi_rows <- function(
    query_id,
    linked
) {
  linked <- linked[!is.na(linked) & nzchar(linked)]

  if (length(linked) == 0L) {
    return(NULL)
  }

  data.frame(
    query_id = query_id,
    linked_type = names(linked),
    linked_value = unname(linked),
    provider = "ncbi",
    stringsAsFactors = FALSE
  )
}


#' NCBI: bind rows, dropping `NULL`
#'
#' @param rows A list of data frames and `NULL`.
#'
#' @return One data.frame; without rows if every element is `NULL`.
#'
#' @noRd
.ncbi_rbind <- function(rows) {
  rows <- rows[!vapply(rows, is.null, logical(1))]

  if (length(rows) == 0L) {
    return(data.frame())
  }

  do.call(rbind, rows)
}
