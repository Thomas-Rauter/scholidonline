# Mixed, repeated and single inputs through the exported functions, against
# a fake NCBI and arXiv. Every element must get the answer it gets alone, and
# each type's identifiers must reach their service together, once each.
#
# The fake services answer like the real ones: their responses have the
# shape of real responses captured on 2026-12-06, cut down to the fields
# scholidonline reads, and arXiv lists its entries in a different order from
# the request.


fake_articles <- data.frame(
  pmid = c("31469695", "23193287"),
  pmcid = c("PMC6784763", "PMC3531190"),
  doi = c("10.1097/EDE.0000000000001091", "10.1093/nar/gks1195"),
  title = c(
    paste(
      "Talc, Asbestos, and Epidemiology: Corporate Influence and",
      "Scientific Incognizance."
    ),
    "GenBank."
  ),
  pubdate = c("2019 Nov", "2013 Jan"),
  source = c("Epidemiology", "Nucleic Acids Res"),
  stringsAsFactors = FALSE
)


fake_arxiv_entries <- c(
  "1207.7214" = paste0(
    "<entry>\n",
    "<id>http://arxiv.org/abs/1207.7214v2</id>\n",
    "<title>Observation of a new particle in the search for the Standard ",
    "Model Higgs boson with the ATLAS detector at the LHC</title>\n",
    "<published>2012-07-31T11:59:59Z</published>\n",
    "<arxiv:journal_ref>Phys.Lett. B716 (2012) 1-29</arxiv:journal_ref>\n",
    "<arxiv:doi>10.1016/j.physletb.2012.08.020</arxiv:doi>\n",
    "<link rel=\"related\" ",
    "href=\"https://doi.org/10.1016/j.physletb.2012.08.020\" ",
    "title=\"doi\"/>\n",
    "</entry>"
  ),
  "2101.00001" = paste0(
    "<entry>\n",
    "<id>http://arxiv.org/abs/2101.00001v1</id>\n",
    "<title>Etat de l'art sur l'application des bandits ",
    "multi-bras</title>\n",
    "<published>2021-01-04T18:12:28Z</published>\n",
    "</entry>"
  )
)


fake_quoted <- function(x) {
  if (length(x) == 0L) {
    return("")
  }

  paste0("\"", x, "\"", collapse = ",")
}


fake_esummary_record <- function(id, db) {
  row <- if (identical(db, "pmc")) {
    match(paste0("PMC", id), fake_articles$pmcid)
  } else {
    match(id, fake_articles$pmid)
  }

  if (is.na(row)) {
    return(
      sprintf("{\"uid\":\"%s\",\"error\":\"cannot get document summary\"}", id)
    )
  }

  a <- fake_articles[row, ]

  if (identical(db, "pmc")) {
    return(
      sprintf(
        paste0(
          "{\"uid\":\"%s\",\"pubdate\":\"%s\",\"source\":\"%s\",",
          "\"title\":\"%s\",\"articleids\":[",
          "{\"idtype\":\"pmid\",\"value\":\"%s\"},",
          "{\"idtype\":\"pmcid\",\"value\":\"%s\"},",
          "{\"idtype\":\"doi\",\"value\":\"%s\"}]}"
        ),
        id, a$pubdate, a$source, a$title, a$pmid, a$pmcid, a$doi
      )
    )
  }

  sprintf(
    paste0(
      "{\"uid\":\"%s\",\"pubdate\":\"%s\",\"source\":\"%s\",",
      "\"title\":\"%s\",\"elocationid\":\"doi: %s\",\"articleids\":[",
      "{\"idtype\":\"pubmed\",\"idtypen\":1,\"value\":\"%s\"},",
      "{\"idtype\":\"pmc\",\"idtypen\":8,\"value\":\"%s\"},",
      "{\"idtype\":\"pmcid\",\"idtypen\":5,\"value\":\"pmc-id: %s;\"},",
      "{\"idtype\":\"doi\",\"idtypen\":3,\"value\":\"%s\"}]}"
    ),
    id, a$pubdate, a$source, a$title, a$doi, id, a$pmcid, a$pmcid, a$doi
  )
}


fake_esummary <- function(ids, db) {
  records <- vapply(
    ids,
    fake_esummary_record,
    character(1),
    db = db
  )

  paste0(
    "{\"header\":{\"type\":\"esummary\",\"version\":\"0.3\"},",
    "\"result\":{\"uids\":[", fake_quoted(ids), "],",
    paste0("\"", ids, "\":", records, collapse = ","),
    "}}"
  )
}


fake_idconv <- function(ids) {
  records <- vapply(
    ids,
    function(id) {
      idtype <- if (grepl("^PMC", id)) {
        "pmcid"
      } else if (grepl("^10\\.", id)) {
        "doi"
      } else {
        "pmid"
      }

      row <- switch(
        idtype,
        pmcid = match(id, fake_articles$pmcid),
        doi = match(tolower(id), tolower(fake_articles$doi)),
        pmid = match(id, fake_articles$pmid)
      )

      if (is.na(row)) {
        value <- if (identical(idtype, "pmid")) id else paste0("\"", id, "\"")

        return(
          sprintf(
            paste0(
              "{\"%s\":%s,\"requested-id\":\"%s\",\"status\":\"error\",",
              "\"errmsg\":\"Identifier not found in PMC\"}"
            ),
            idtype, value, id
          )
        )
      }

      a <- fake_articles[row, ]

      sprintf(
        paste0(
          "{\"doi\":\"%s\",\"pmcid\":\"%s\",\"pmid\":%s,",
          "\"requested-id\":\"%s\"}"
        ),
        a$doi, a$pmcid, a$pmid, id
      )
    },
    character(1)
  )

  paste0(
    "{\"status\":\"ok\",\"records\":[",
    paste(records, collapse = ","),
    "]}"
  )
}


fake_esearch <- function(term) {
  dois <- regmatches(term, gregexpr("\"[^\"]+\"\\[DOI\\]", term))[[1]]
  dois <- tolower(sub("^\"([^\"]+)\"\\[DOI\\]$", "\\1", dois))
  pmids <- fake_articles$pmid[tolower(fake_articles$doi) %in% dois]

  sprintf(
    paste0(
      "{\"header\":{\"type\":\"esearch\",\"version\":\"0.3\"},",
      "\"esearchresult\":{\"count\":\"%d\",\"retmax\":\"%d\",",
      "\"retstart\":\"0\",\"idlist\":[%s]}}"
    ),
    length(pmids), length(pmids), fake_quoted(pmids)
  )
}


fake_arxiv <- function(ids) {
  keys <- sub("v[0-9]+$", "", ids)
  entries <- fake_arxiv_entries[intersect(rev(keys), names(fake_arxiv_entries))]

  paste0(
    "<?xml version='1.0' encoding='UTF-8'?>\n",
    "<feed xmlns:opensearch=\"http://a9.com/-/spec/opensearch/1.1/\" ",
    "xmlns:arxiv=\"http://arxiv.org/schemas/atom\" ",
    "xmlns=\"http://www.w3.org/2005/Atom\">\n",
    "<opensearch:totalResults>", length(entries),
    "</opensearch:totalResults>\n",
    paste(entries, collapse = "\n"),
    "\n</feed>"
  )
}


fake_query <- function(url) {
  query <- sub("^[^?]*\\?", "", url)
  parts <- strsplit(query, "&", fixed = TRUE)[[1]]
  values <- vapply(
    sub("^[^=]*=", "", parts),
    utils::URLdecode,
    character(1),
    USE.NAMES = FALSE
  )

  stats::setNames(as.list(values), sub("=.*$", "", parts))
}


# Answers requests to NCBI E-utilities, the PMC ID Converter and arXiv, and
# gives 404 for anything else. Returns an environment whose `urls` element
# lists the requests in order.
local_fake_services <- function(env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$urls <- character()

  local_no_throttle(env = env)

  httr2::local_mocked_responses(
    function(req) {
      url <- req$url
      calls$urls <- c(calls$urls, url)
      path <- sub("\\?.*$", "", url)
      query <- fake_query(url)
      split_ids <- function(x) strsplit(x, ",", fixed = TRUE)[[1]]

      if (grepl("esummary\\.fcgi$", path)) {
        body <- fake_esummary(split_ids(query$id), query$db)
      } else if (grepl("esearch\\.fcgi$", path)) {
        body <- fake_esearch(query$term)
      } else if (grepl("/idconv/", path)) {
        body <- fake_idconv(split_ids(query$ids))
      } else if (grepl("^https://export\\.arxiv\\.org/", path)) {
        return(
          httr2::response(
            status_code = 200L,
            headers = list(`Content-Type` = "application/atom+xml"),
            body = charToRaw(fake_arxiv(split_ids(query$id_list)))
          )
        )
      } else {
        return(httr2::response(status_code = 404L))
      }

      httr2::response(
        status_code = 200L,
        headers = list(`Content-Type` = "application/json"),
        body = charToRaw(body)
      )
    },
    env = env
  )

  calls
}


# The same identifiers, each once found and once not, with repeats, a
# missing value and a value that is no identifier.
mixed_ids <- c(
  "31469695", "PMC6784763", "1207.7214", "99999999", "PMC999999999",
  "2101.99999", "23193287", "PMC3531190", "2101.00001", "31469695",
  "PMC6784763", "1207.7214v2", NA, "not an id", "23193287"
)


one_at_a_time <- function(fun, x, ...) {
  out <- lapply(x, fun, ..., quiet = TRUE)

  if (is.data.frame(out[[1]])) {
    out <- do.call(rbind, out)
    rownames(out) <- NULL
    return(out)
  }

  unlist(out)
}


testthat::test_that(
  "id_exists() gives each element of a mixed vector its own answer (B15)",
  {
    local_fake_services()

    mixed <- id_exists(mixed_ids, quiet = TRUE)

    testthat::expect_identical(
      mixed,
      c(
        TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE,
        TRUE, TRUE, NA, NA, TRUE
      )
    )
    testthat::expect_identical(mixed, one_at_a_time(id_exists, mixed_ids))
  }
)


testthat::test_that(
  "id_metadata() gives each element of a mixed vector its own row (B15, B5)",
  {
    local_fake_services()

    mixed <- id_metadata(mixed_ids, quiet = TRUE)

    testthat::expect_identical(
      mixed$title[c(1, 4, 7, 8, 12)],
      c(
        fake_articles$title[[1]],
        NA,
        "GenBank.",
        "GenBank.",
        paste(
          "Observation of a new particle in the search for the Standard",
          "Model Higgs boson with the ATLAS detector at the LHC"
        )
      )
    )
    testthat::expect_identical(
      mixed$provider,
      c(
        "ncbi", "ncbi", "arxiv", NA, NA, NA, "ncbi", "ncbi", "arxiv",
        "ncbi", "ncbi", "arxiv", NA, NA, "ncbi"
      )
    )
    testthat::expect_identical(mixed, one_at_a_time(id_metadata, mixed_ids))
  }
)


testthat::test_that(
  "id_links() gives each element of a mixed vector its own rows (B15)",
  {
    local_fake_services()

    mixed <- id_links(mixed_ids, quiet = TRUE)
    rownames(mixed) <- NULL

    testthat::expect_identical(
      unique(mixed$query),
      c(
        "31469695", "PMC6784763", "1207.7214", "23193287", "PMC3531190",
        "1207.7214v2"
      )
    )
    testthat::expect_identical(
      mixed$linked_id[mixed$query == "1207.7214"],
      "10.1016/j.physletb.2012.08.020"
    )
    testthat::expect_identical(mixed, one_at_a_time(id_links, mixed_ids))
  }
)


testthat::test_that(
  "id_convert() gives each element of a mixed vector its own answer (B15)",
  {
    local_fake_services()

    x <- c(
      "31469695", "PMC3531190", "10.1093/nar/gks1195", "99999999",
      "PMC999999999", "10.1000/missing", "10.1097/EDE.0000000000001091",
      "31469695", NA
    )

    for (to in c("doi", "pmid", "pmcid")) {
      mixed <- id_convert(x, to = to, quiet = TRUE)
      testthat::expect_identical(
        mixed,
        one_at_a_time(id_convert, x, to = to),
        info = to
      )
    }

    testthat::expect_identical(
      id_convert(x, to = "pmcid", quiet = TRUE),
      c(
        "PMC6784763", "PMC3531190", "PMC3531190", NA, "PMC999999999", NA,
        "PMC6784763", "PMC6784763", NA
      )
    )
  }
)


testthat::test_that(
  "a mixed vector sends each type to its service in one request (B15)",
  {
    calls <- local_fake_services()

    out <- id_exists(
      c("31469695", "PMC6784763", "23193287", "PMC3531190"),
      quiet = TRUE
    )

    testthat::expect_identical(out, rep(TRUE, 4L))
    testthat::expect_identical(
      calls$urls,
      c(
        paste0(
          "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
          "?db=pubmed&id=31469695%2C23193287&retmode=json"
        ),
        paste0(
          "https://www.ncbi.nlm.nih.gov/pmc/utils/idconv/v1.0/",
          "?format=json&ids=PMC6784763%2CPMC3531190"
        )
      )
    )
  }
)


testthat::test_that("repeated identifiers are sent once (F3)", {
  calls <- local_fake_services()

  out <- id_exists(
    c("31469695", "31469695", "23193287", "31469695", "pubmed:23193287"),
    type = "pmid",
    quiet = TRUE
  )

  testthat::expect_identical(out, rep(TRUE, 5L))
  testthat::expect_identical(
    calls$urls,
    paste0(
      "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
      "?db=pubmed&id=31469695%2C23193287&retmode=json"
    )
  )
})


testthat::test_that(
  "id_links() skips auto-detected types without link discovery (B13)",
  {
    local_fake_services()

    out <- id_links(c("31469695", "P12345"), quiet = TRUE)

    testthat::expect_identical(unique(out$query), "31469695")
    testthat::expect_setequal(
      out$linked_id,
      c("PMC6784763", "10.1097/EDE.0000000000001091")
    )
  }
)


testthat::test_that(
  "id_links() still errors for an explicit type without link discovery",
  {
    testthat::expect_error(
      id_links("P12345", type = "uniprot"),
      "Operation `links` not supported for type `uniprot`\\."
    )
  }
)
