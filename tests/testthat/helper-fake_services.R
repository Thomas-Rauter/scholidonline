# Fake services for offline tests of the exported functions: NCBI
# E-utilities, the PMC ID Converter, arXiv, Europe PMC, Crossref and doi.org.
#
# The fakes answer like the real services: their responses have the shape of
# real responses captured on 2026-12-06, cut down to the fields
# scholidonline reads, and arXiv lists its entries in a different order from
# the request. Each knows the three articles in `fake_articles`, the third of
# which is in PubMed but not in PMC, so the PMC ID Converter doesn't know it;
# Crossref knows only the second, and doi.org also knows the arXiv DOI
# `fake_datacite_doi`, which only DataCite has.


fake_articles <- data.frame(
  pmid = c("31469695", "23193287", "1"),
  pmcid = c("PMC6784763", "PMC3531190", NA),
  doi = c(
    "10.1097/EDE.0000000000001091",
    "10.1093/nar/gks1195",
    "10.1016/0006-2944(75)90147-7"
  ),
  title = c(
    paste(
      "Talc, Asbestos, and Epidemiology: Corporate Influence and",
      "Scientific Incognizance."
    ),
    "GenBank.",
    "Formate assay in body fluids: application in methanol poisoning."
  ),
  pubdate = c("2019 Nov", "2013 Jan", "1975 Jun"),
  source = c("Epidemiology", "Nucleic Acids Res", "Biochem Med"),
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

  # Articles that are not in PMC have no "pmc" or "pmcid" article IDs, and
  # older ones an empty elocationid.
  pmc <- if (is.na(a$pmcid)) {
    ""
  } else {
    sprintf(
      paste0(
        "{\"idtype\":\"pmc\",\"idtypen\":8,\"value\":\"%s\"},",
        "{\"idtype\":\"pmcid\",\"idtypen\":5,\"value\":\"pmc-id: %s;\"},"
      ),
      a$pmcid, a$pmcid
    )
  }
  elocationid <- if (is.na(a$pmcid)) "" else paste0("doi: ", a$doi)

  sprintf(
    paste0(
      "{\"uid\":\"%s\",\"pubdate\":\"%s\",\"source\":\"%s\",",
      "\"title\":\"%s\",\"elocationid\":\"%s\",\"articleids\":[",
      "{\"idtype\":\"pubmed\",\"idtypen\":1,\"value\":\"%s\"},%s",
      "{\"idtype\":\"doi\",\"idtypen\":3,\"value\":\"%s\"}]}"
    ),
    id, a$pubdate, a$source, a$title, elocationid, id, pmc, a$doi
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

      if (is.na(row) || is.na(fake_articles$pmcid[[row]])) {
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


# Europe PMC search. Its queries ask for one PMID, PMCID or DOI.
fake_epmc_search <- function(query) {
  row <- if (grepl("^EXT_ID:[0-9]+ AND SRC:MED$", query)) {
    match(sub("^EXT_ID:([0-9]+) .*$", "\\1", query), fake_articles$pmid)
  } else if (grepl("^PMCID:", query)) {
    match(sub("^PMCID:", "", query), fake_articles$pmcid)
  } else if (grepl("^DOI:\"", query)) {
    match(
      tolower(sub("^DOI:\"(.*)\"$", "\\1", query)),
      tolower(fake_articles$doi)
    )
  } else {
    NA_integer_
  }

  result <- ""

  if (!is.na(row)) {
    a <- fake_articles[row, ]
    pmcid <- if (is.na(a$pmcid)) "" else sprintf("\"pmcid\":\"%s\",", a$pmcid)
    result <- sprintf(
      paste0(
        "{\"id\":\"%s\",\"source\":\"MED\",\"pmid\":\"%s\",%s",
        "\"doi\":\"%s\",\"title\":\"%s\",",
        "\"journalTitle\":\"%s\",\"pubYear\":\"%s\"}"
      ),
      a$pmid, a$pmid, pmcid, a$doi, a$title, a$source,
      substr(a$pubdate, 1L, 4L)
    )
  }

  sprintf(
    paste0(
      "{\"version\":\"6.9\",\"hitCount\":%d,",
      "\"resultList\":{\"result\":[%s]}}"
    ),
    as.integer(!is.na(row)), result
  )
}


# A Crossref work, or NULL for a DOI Crossref doesn't have.
fake_crossref_work <- function(doi) {
  if (!identical(tolower(doi), "10.1093/nar/gks1195")) {
    return(NULL)
  }

  paste0(
    "{\"status\":\"ok\",\"message-type\":\"work\",\"message\":{",
    "\"DOI\":\"10.1093/nar/gks1195\",\"title\":[\"GenBank\"],",
    "\"container-title\":[\"Nucleic Acids Research\"],",
    "\"issued\":{\"date-parts\":[[2012,11,26]]},",
    "\"URL\":\"https://doi.org/10.1093/nar/gks1195\"}}"
  )
}


fake_datacite_doi <- "10.48550/arXiv.2101.00001"


# The CSL JSON record doi.org serves, or NULL for a DOI it doesn't know.
fake_doi_org_csl <- function(doi) {
  if (identical(tolower(doi), tolower(fake_datacite_doi))) {
    return(
      paste0(
        "{\"type\":\"article\",",
        "\"id\":\"https://doi.org/10.48550/arxiv.2101.00001\",",
        "\"issued\":{\"date-parts\":[[2021]]},",
        "\"DOI\":\"10.48550/ARXIV.2101.00001\",\"publisher\":\"arXiv\",",
        "\"title\":\"Etat de l'art sur l'application des bandits ",
        "multi-bras\",\"URL\":\"https://arxiv.org/abs/2101.00001\"}"
      )
    )
  }

  row <- match(tolower(doi), tolower(fake_articles$doi))

  if (is.na(row)) {
    return(NULL)
  }

  a <- fake_articles[row, ]

  sprintf(
    paste0(
      "{\"type\":\"article-journal\",\"DOI\":\"%s\",",
      "\"title\":\"%s\",\"container-title\":\"%s\",",
      "\"issued\":{\"date-parts\":[[%s]]},",
      "\"URL\":\"https://doi.org/%s\"}"
    ),
    a$doi, a$title, a$source, substr(a$pubdate, 1L, 4L), a$doi
  )
}


# NCBI's answer to a request over its rate limit. The status and headers are
# those E-utilities sent the live-test workflow on 2026-12-09; the body is
# the one NCBI documents, with an example address.
fake_rate_limited <- function() {
  httr2::response(
    status_code = 429L,
    headers = list(
      `Content-Type` = "application/json",
      `Retry-After` = "2",
      `X-RateLimit-Limit` = "3",
      `X-RateLimit-Remaining` = "0"
    ),
    body = charToRaw(
      paste0(
        "{\"error\":\"API rate limit exceeded\",",
        "\"api-key\":\"203.0.113.7\",\"count\":\"4\",\"limit\":\"3\"}"
      )
    )
  )
}


# Answers requests to the fake services, and gives 404 for anything else.
# The services named in `down` (any of "ncbi", "arxiv", "epmc", "crossref"
# and "doi.org") answer 503 instead, and those named in `busy` answer their
# first request with fake_rate_limited(). Requests skip the throttles and
# the wait before a retry unless `throttle` is TRUE, and carry no contact
# email or NCBI API key (local_no_contact() in helpers.R). Returns an
# environment whose `urls` element lists the requests in order.
local_fake_services <- function(
    down = character(),
    busy = character(),
    throttle = FALSE,
    env = parent.frame()
) {
  calls <- new.env(parent = emptyenv())
  calls$urls <- character()
  turned_away <- character()
  local_no_contact(env = env)

  if (!throttle) {
    local_no_throttle(env = env)
  }

  respond <- function(body, type = "application/json") {
    if (is.null(body)) {
      return(
        httr2::response(
          status_code = 404L,
          headers = list(`Content-Type` = "text/plain"),
          body = charToRaw("Resource not found.")
        )
      )
    }

    httr2::response(
      status_code = 200L,
      headers = list(`Content-Type` = type),
      body = charToRaw(body)
    )
  }

  httr2::local_mocked_responses(
    function(req) {
      url <- req$url
      calls$urls <- c(calls$urls, url)
      path <- sub("\\?.*$", "", url)
      query <- fake_query(url)
      split_ids <- function(x) strsplit(x, ",", fixed = TRUE)[[1]]
      path_id <- function(prefix) {
        utils::URLdecode(sub(prefix, "", path))
      }

      service <- if (grepl("^https://(eutils|pmc)\\.ncbi\\.", path)) {
        "ncbi"
      } else if (grepl("^https://export\\.arxiv\\.org/", path)) {
        "arxiv"
      } else if (grepl("^https://www\\.ebi\\.ac\\.uk/europepmc/", path)) {
        "epmc"
      } else if (grepl("^https://api\\.crossref\\.org/works/", path)) {
        "crossref"
      } else if (grepl("^https://doi\\.org/", path)) {
        "doi.org"
      } else {
        NA_character_
      }

      if (is.na(service)) {
        return(httr2::response(status_code = 404L))
      }

      if (service %in% down) {
        return(httr2::response(status_code = 503L))
      }

      if (service %in% setdiff(busy, turned_away)) {
        turned_away <<- c(turned_away, service)
        return(fake_rate_limited())
      }

      switch(
        service,
        ncbi = if (grepl("esummary\\.fcgi$", path)) {
          respond(fake_esummary(split_ids(query$id), query$db))
        } else if (grepl("esearch\\.fcgi$", path)) {
          respond(fake_esearch(query$term))
        } else {
          respond(fake_idconv(split_ids(query$ids)))
        },
        arxiv = respond(
          fake_arxiv(split_ids(query$id_list)),
          type = "application/atom+xml"
        ),
        epmc = respond(fake_epmc_search(query$query)),
        crossref = respond(
          fake_crossref_work(path_id("^https://api\\.crossref\\.org/works/"))
        ),
        "doi.org" = respond(
          fake_doi_org_csl(path_id("^https://doi\\.org/")),
          type = "application/vnd.citationstyles.csl+json"
        )
      )
    },
    env = env
  )

  calls
}
