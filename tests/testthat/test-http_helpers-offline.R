# The HTTP layer (R/http_helpers.R), first function by function, then through
# the exported functions. The second part answers requests with
# httr2::local_mocked_responses(), so the requests are built and sent by the
# package's own code all the way down to httr2.


fake_http_bindings <- function(
    status = 200L,
    json = list(ok = TRUE),
    perform_null = FALSE
) {
  calls <- new.env(parent = emptyenv())
  calls$url <- NULL
  calls$headers <- NULL
  calls$is_error <- NULL

  list(
    bindings = list(
      .scholidonline_request = function(url) {
        calls$url <- url
        structure(list(url = url), class = "fake_req")
      },
      .scholidonline_req_headers = function(req, ...) {
        calls$headers <- list(...)
        req
      },
      .scholidonline_req_error = function(req, is_error) {
        calls$is_error <- is_error
        req
      },
      .scholidonline_req_perform_safe = function(req) {
        if (isTRUE(perform_null)) {
          return(NULL)
        }
        structure(list(), class = "fake_resp")
      },
      .scholidonline_resp_status = function(resp) {
        status
      },
      .scholidonline_resp_header = function(resp, header) {
        NULL
      },
      .scholidonline_http_retry_sleep = function(seconds) {
        invisible(NULL)
      },
      .scholidonline_resp_body_json = function(resp, ...) {
        if (is.null(json)) {
          stop("bad json", call. = FALSE)
        }
        json
      },
      .package = "scholidonline"
    ),
    calls = calls
  )
}


# Function by function ---------------------------------------------------------


testthat::test_that(
  ".scholidonline_url() percent-encodes path segments and query values",
  {
    testthat::expect_identical(
      .scholidonline_url(
        base = "https://example.org/api",
        path = c("10.1000/ABC%20def#x", "works")
      ),
      "https://example.org/api/10.1000%2FABC%2520def%23x/works"
    )

    testthat::expect_identical(
      .scholidonline_url(
        base = "https://example.org/api",
        query = list(
          term = "\"10.1000/a&b\"[DOI] OR x",
          skipped = NULL,
          id = c("hep-ex/0307015", "0706.0001"),
          n = 2L
        )
      ),
      paste0(
        "https://example.org/api",
        "?term=%2210.1000%2Fa%26b%22%5BDOI%5D%20OR%20x",
        "&id=hep-ex%2F0307015,0706.0001",
        "&n=2"
      )
    )

    testthat::expect_identical(
      .scholidonline_url(
        base = "https://example.org/api",
        path = "café"
      ),
      "https://example.org/api/caf%C3%A9"
    )

    testthat::expect_identical(
      .scholidonline_url(base = "https://example.org/api"),
      "https://example.org/api"
    )
  }
)


testthat::test_that(
  ".scholidonline_url_add_query() adds only parameters the URL lacks",
  {
    testthat::expect_identical(
      .scholidonline_url_add_query(
        url = "https://example.org/api?id=1",
        query = list(tool = "x", email = "a b@c.org", skipped = NULL)
      ),
      "https://example.org/api?id=1&tool=x&email=a%20b%40c.org"
    )

    testthat::expect_identical(
      .scholidonline_url_add_query(
        url = "https://example.org/api/10.1000%2Fx",
        query = list(mailto = "a@c.org")
      ),
      "https://example.org/api/10.1000%2Fx?mailto=a%40c.org"
    )

    testthat::expect_identical(
      .scholidonline_url_add_query(
        url = "https://example.org/api?api_key=mine&id=1",
        query = list(api_key = "option", tool = "x")
      ),
      "https://example.org/api?api_key=mine&id=1&tool=x"
    )

    testthat::expect_identical(
      .scholidonline_url_add_query(
        url = "https://example.org/api",
        query = list(email = NULL)
      ),
      "https://example.org/api"
    )
  }
)


testthat::test_that(
  ".scholidonline_request() sets the User-Agent and the timeout",
  {
    req <- .scholidonline_request("https://example.org")

    testthat::expect_identical(
      req$options$useragent,
      paste0(
        "scholidonline/",
        utils::packageVersion("scholidonline"),
        " (+https://thomas-rauter.github.io/scholidonline/)"
      )
    )
    testthat::expect_identical(
      req$options$timeout_ms,
      .scholidonline_http_timeout * 1000
    )
  }
)


testthat::test_that(
  ".scholidonline_http_json() sends one throttled request and parses it",
  {
    local_no_contact()
    throttle <- local_no_throttle()
    mock <- fake_http_bindings(json = list(a = 1L))
    do.call(testthat::local_mocked_bindings, mock$bindings)

    out <- .scholidonline_http_json(
      url = "https://example.org/api?id=1",
      service = "ncbi",
      quiet = FALSE,
      headers = c(Accept = "application/json")
    )

    testthat::expect_identical(out, list(a = 1L))
    testthat::expect_identical(
      mock$calls$url,
      "https://example.org/api?id=1&tool=scholidonline"
    )
    testthat::expect_identical(
      mock$calls$headers,
      list(Accept = "application/json")
    )
    testthat::expect_false(mock$calls$is_error("any response"))
    testthat::expect_identical(throttle$services, "ncbi")
  }
)


testthat::test_that(
  ".scholidonline_http_json() warns and returns NULL when a request fails",
  {
    local_no_throttle()

    mock <- fake_http_bindings(perform_null = TRUE)
    do.call(testthat::local_mocked_bindings, mock$bindings)
    testthat::expect_warning(
      out <- .scholidonline_http_json(
        url = "https://example.org",
        service = "epmc",
        quiet = FALSE
      ),
      "Europe PMC request failed.",
      fixed = TRUE
    )
    testthat::expect_null(out)

    mock <- fake_http_bindings(status = 500L)
    do.call(testthat::local_mocked_bindings, mock$bindings)
    testthat::expect_warning(
      out <- .scholidonline_http_json(
        url = "https://example.org",
        service = "crossref",
        quiet = FALSE
      ),
      "Crossref request returned HTTP 500.",
      fixed = TRUE
    )
    testthat::expect_null(out)

    mock <- fake_http_bindings(json = NULL)
    do.call(testthat::local_mocked_bindings, mock$bindings)
    testthat::expect_warning(
      out <- .scholidonline_http_json(
        url = "https://example.org",
        service = "ncbi",
        quiet = FALSE
      ),
      "NCBI response could not be parsed as JSON.",
      fixed = TRUE
    )
    testthat::expect_null(out)

    testthat::expect_no_warning(
      out <- .scholidonline_http_json(
        url = "https://example.org",
        service = "ncbi",
        quiet = TRUE
      )
    )
    testthat::expect_null(out)
  }
)


testthat::test_that(
  ".scholidonline_http_json() treats 404 as silent when asked",
  {
    mock <- fake_http_bindings(status = 404L)
    do.call(testthat::local_mocked_bindings, mock$bindings)

    testthat::expect_no_warning(
      out <- .scholidonline_http_json(
        url = "https://example.org",
        service = "orcid",
        quiet = FALSE,
        silent_404 = TRUE
      )
    )
    testthat::expect_null(out)

    testthat::expect_warning(
      .scholidonline_http_json(
        url = "https://example.org",
        service = "orcid",
        quiet = FALSE
      ),
      "ORCID request returned HTTP 404.",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_http_exists() maps statuses to TRUE, FALSE and NA",
  {
    exists_for <- function(...) {
      mock <- fake_http_bindings(...)
      do.call(testthat::local_mocked_bindings, mock$bindings)
      .scholidonline_http_exists(
        url = "https://example.org",
        service = "ror",
        quiet = TRUE
      )
    }

    testthat::expect_true(exists_for(status = 200L))
    testthat::expect_false(exists_for(status = 404L))
    testthat::expect_identical(exists_for(status = 503L), NA)
    testthat::expect_identical(exists_for(perform_null = TRUE), NA)
  }
)


testthat::test_that(
  ".scholidonline_http_perform() throttles only the services with a limit",
  {
    throttle <- local_no_throttle()
    mock <- fake_http_bindings()
    do.call(testthat::local_mocked_bindings, mock$bindings)

    for (service in names(.scholidonline_service_labels)) {
      .scholidonline_http_perform(
        url = "https://example.org",
        service = service,
        quiet = TRUE
      )
    }

    testthat::expect_identical(
      sort(throttle$services),
      c("arxiv", "epmc", "ncbi")
    )
  }
)


testthat::test_that(
  ".scholidonline_http_retry_wait() follows Retry-After after 429 and 503",
  {
    wait_for <- function(status, retry_after = NULL) {
      headers <- if (is.null(retry_after)) {
        list()
      } else {
        list(`Retry-After` = retry_after)
      }

      .scholidonline_http_retry_wait(
        resp = httr2::response(status_code = status, headers = headers)
      )
    }

    testthat::expect_identical(wait_for(429L, "2"), 2)
    testthat::expect_identical(wait_for(429L, "0"), 0)
    testthat::expect_identical(
      wait_for(429L, as.character(.scholidonline_http_retry_max_wait)),
      .scholidonline_http_retry_max_wait
    )
    testthat::expect_identical(
      wait_for(503L),
      .scholidonline_http_retry_default_wait
    )

    testthat::expect_null(
      wait_for(429L, as.character(.scholidonline_http_retry_max_wait + 1))
    )
    testthat::expect_null(wait_for(503L, "Wed, 09 Dec 2026 15:16:19 GMT"))
    testthat::expect_null(wait_for(200L))
    testthat::expect_null(wait_for(404L))
    testthat::expect_null(wait_for(500L, "2"))
    testthat::expect_null(.scholidonline_http_retry_wait(resp = NULL))
  }
)


testthat::test_that(
  ".scholidonline_http_perform() sends a turned-away request once more",
  {
    throttle <- local_no_throttle()
    answers <- list()
    sent <- 0L

    testthat::local_mocked_bindings(
      .scholidonline_req_perform_safe = function(req) {
        sent <<- sent + 1L
        answers[[sent]]
      }
    )

    perform <- function(...) {
      answers <<- list(...)
      sent <<- 0L
      .scholidonline_http_perform(
        url = "https://example.org",
        service = "ncbi",
        quiet = TRUE
      )
    }

    resp <- perform(fake_rate_limited(), httr2::response(status_code = 200L))
    testthat::expect_identical(.scholidonline_resp_status(resp), 200L)
    testthat::expect_identical(sent, 2L)
    testthat::expect_identical(throttle$waits, 2)
    testthat::expect_identical(throttle$services, c("ncbi", "ncbi"))

    # A second refusal is the answer; there is no third request.
    resp <- perform(fake_rate_limited(), fake_rate_limited())
    testthat::expect_identical(.scholidonline_resp_status(resp), 429L)
    testthat::expect_identical(sent, 2L)

    # Failed requests and other statuses are not sent again.
    testthat::expect_null(perform(NULL))
    testthat::expect_identical(sent, 1L)
    resp <- perform(httr2::response(status_code = 500L))
    testthat::expect_identical(sent, 1L)
    testthat::expect_identical(throttle$waits, c(2, 2))
  }
)


testthat::test_that(
  ".scholidonline_in_chunks() keeps input order for vectors and frames",
  {
    sizes <- integer()
    out <- .scholidonline_in_chunks(
      x = letters[1:5],
      size = 2L,
      fun = function(x, suffix) {
        sizes <<- c(sizes, length(x))
        paste0(x, suffix)
      },
      suffix = "!"
    )

    testthat::expect_identical(sizes, c(2L, 2L, 1L))
    testthat::expect_identical(out, paste0(letters[1:5], "!"))

    out <- .scholidonline_in_chunks(
      x = letters[1:3],
      size = 2L,
      fun = function(x) {
        if (identical(x, "c")) {
          return(data.frame())
        }
        data.frame(id = x)
      }
    )

    testthat::expect_identical(out, data.frame(id = c("a", "b")))
  }
)


# Through the exported functions -----------------------------------------------


# Sends a request for every type, operation and provider in the registry,
# each answered with HTTP 503. Returns the requests, each with the provider
# its host belongs to as `provider`.
send_every_request <- function() {
  examples <- c(
    arxiv = "2101.00001",
    assembly = "GCF_000001405.40",
    bioproject = "PRJNA257197",
    doi = "10.1000/xyz123",
    geo = "GSE2553",
    openalex = "W2741809807",
    orcid = "0000-0002-1825-0097",
    pmcid = "PMC3531190",
    pmid = "23193287",
    refseq = "NM_000546.6",
    ror = "05dxps055",
    sra = "SRR1234567",
    uniprot = "P12345"
  )
  testthat::expect_setequal(names(examples), scholidonline_types())

  requests <- list()
  httr2::local_mocked_responses(
    function(req) {
      requests[[length(requests) + 1L]] <<- req
      httr2::response(status_code = 503L)
    }
  )

  for (type in scholidonline_types()) {
    entry <- .scholidonline_registry()[[type]]
    x <- examples[[type]]

    for (op in intersect(c("exists", "links", "meta"), names(entry))) {
      fun <- switch(
        op,
        exists = id_exists,
        links = id_links,
        meta = id_metadata
      )
      for (provider in setdiff(entry[[op]]$providers, "auto")) {
        fun(x, type = type, provider = provider, quiet = TRUE)
      }
    }

    for (to in names(entry$convert)) {
      for (provider in setdiff(entry$convert[[to]]$providers, "auto")) {
        id_convert(x, to = to, from = type, provider = provider, quiet = TRUE)
      }
    }
  }

  host_provider <- c(
    "api.crossref.org" = "crossref",
    "api.openalex.org" = "openalex",
    "api.ror.org" = "ror",
    "doi.org" = "doi.org",
    "eutils.ncbi.nlm.nih.gov" = "ncbi",
    "export.arxiv.org" = "arxiv",
    "pmc.ncbi.nlm.nih.gov" = "ncbi",
    "pub.orcid.org" = "orcid",
    "rest.uniprot.org" = "uniprot",
    "www.ebi.ac.uk" = "epmc"
  )

  lapply(
    requests,
    function(req) {
      req$provider <- unname(
        host_provider[httr2::url_parse(req$url)$hostname]
      )
      req
    }
  )
}


# The value of one query parameter in each request, NA where it is absent.
query_param <- function(requests, name) {
  vapply(
    requests,
    function(req) {
      httr2::url_parse(req$url)$query[[name]] %||% NA_character_
    },
    character(1)
  )
}


testthat::test_that(
  "every request has the User-Agent and a timeout, and is throttled (B16)",
  {
    throttle <- local_no_throttle()
    requests <- send_every_request()
    providers <- vapply(requests, function(req) req$provider, character(1))

    testthat::expect_false(anyNA(providers))
    testthat::expect_setequal(providers, .scholidonline_providers())

    user_agents <- vapply(
      requests,
      function(req) req$options$useragent %||% NA_character_,
      character(1)
    )
    testthat::expect_identical(
      unique(user_agents),
      paste0(
        "scholidonline/",
        utils::packageVersion("scholidonline"),
        " (+https://thomas-rauter.github.io/scholidonline/)"
      )
    )

    timeouts <- vapply(
      requests,
      function(req) req$options$timeout_ms %||% NA_real_,
      numeric(1)
    )
    testthat::expect_identical(
      unique(timeouts),
      .scholidonline_http_timeout * 1000
    )

    throttled <- providers[providers %in% c("arxiv", "epmc", "ncbi")]
    testthat::expect_identical(sort(throttle$services), sort(throttled))
  }
)


testthat::test_that(
  "every NCBI request names the tool, and no request has an address (F4)",
  {
    local_no_throttle()
    local_no_contact()
    requests <- send_every_request()
    ncbi <- vapply(requests, function(req) req$provider == "ncbi", logical(1))

    testthat::expect_true(any(ncbi))
    testthat::expect_identical(
      unique(query_param(requests, "tool")[ncbi]),
      "scholidonline"
    )
    testthat::expect_true(all(is.na(query_param(requests, "tool")[!ncbi])))

    for (name in c("email", "mailto", "api_key")) {
      testthat::expect_true(all(is.na(query_param(requests, name))))
    }
  }
)


testthat::test_that(
  "the contact email goes to NCBI and Crossref, the key to E-utilities (F4)",
  {
    local_no_throttle()
    rlang::local_options(
      scholidonline.email = "lab@institute.example",
      scholidonline.ncbi.api_key = "NCBIKEY123"
    )
    requests <- send_every_request()
    providers <- vapply(requests, function(req) req$provider, character(1))
    eutils <- vapply(
      requests,
      function(req) {
        httr2::url_parse(req$url)$hostname == "eutils.ncbi.nlm.nih.gov"
      },
      logical(1)
    )
    ncbi <- providers == "ncbi"
    crossref <- providers == "crossref"

    testthat::expect_true(any(eutils) && any(ncbi & !eutils) && any(crossref))
    testthat::expect_identical(
      unique(query_param(requests, "email")[ncbi]),
      "lab@institute.example"
    )
    testthat::expect_identical(
      unique(query_param(requests, "api_key")[eutils]),
      "NCBIKEY123"
    )
    testthat::expect_true(all(is.na(query_param(requests, "api_key")[!eutils])))
    testthat::expect_identical(
      unique(query_param(requests, "mailto")[crossref]),
      "lab@institute.example"
    )

    urls <- vapply(requests, function(req) req$url, character(1))
    testthat::expect_false(
      any(grepl("institute.example|NCBIKEY123", urls[!ncbi & !crossref]))
    )
  }
)


testthat::test_that(
  "identifiers are percent-encoded in request URLs (B8)",
  {
    local_no_contact()
    urls <- character()
    httr2::local_mocked_responses(
      function(req) {
        urls <<- c(urls, req$url)
        httr2::response(status_code = 200L)
      }
    )

    x <- "10.1000/ABC%20def#x"

    testthat::expect_true(id_exists(x, type = "doi", provider = "doi.org"))
    testthat::expect_true(id_exists(x, type = "doi", provider = "crossref"))
    testthat::expect_identical(
      urls,
      c(
        "https://doi.org/10.1000%2FABC%2520def%23x",
        "https://api.crossref.org/works/10.1000%2FABC%2520def%23x"
      )
    )
  }
)


testthat::test_that(
  "a failed request gives NA and a warning instead of an error (B10)",
  {
    local_no_throttle()
    httr2::local_mocked_responses(
      function(req) {
        stop("Failed to perform HTTP request.", call. = FALSE)
      }
    )

    testthat::expect_warning(
      out <- id_exists(
        c("23193287", "31452104"),
        type = "pmid",
        provider = "ncbi"
      ),
      "NCBI request failed.",
      fixed = TRUE
    )
    testthat::expect_identical(out, c(NA, NA))

    testthat::expect_warning(
      out <- id_convert(
        "23193287",
        to = "doi",
        from = "pmid",
        provider = "epmc"
      ),
      "Europe PMC request failed.",
      fixed = TRUE
    )
    testthat::expect_identical(out, NA_character_)
  }
)


testthat::test_that(
  "a response that is not JSON gives NA and a warning (B10)",
  {
    local_no_throttle()
    httr2::local_mocked_responses(
      function(req) {
        httr2::response(
          status_code = 200L,
          headers = list(`Content-Type` = "text/html"),
          body = charToRaw("<html>Service unavailable</html>")
        )
      }
    )

    testthat::expect_warning(
      out <- id_exists(
        c("23193287", "31452104"),
        type = "pmid",
        provider = "ncbi"
      ),
      "NCBI response could not be parsed as JSON.",
      fixed = TRUE
    )
    testthat::expect_identical(out, c(NA, NA))
  }
)


testthat::test_that(
  "more than 200 PMCIDs or PMIDs are sent in chunks of 200 (B3)",
  {
    local_no_throttle()
    sent <- list()
    httr2::local_mocked_responses(
      function(req) {
        query <- httr2::url_parse(req$url)$query
        ids <- strsplit(query$ids %||% query$id, ",", fixed = TRUE)[[1L]]
        sent[[length(sent) + 1L]] <<- ids

        if (!is.null(query$ids)) {
          records <- lapply(
            ids,
            function(id) list(`requested-id` = id, pmcid = id, pmid = "1")
          )
          return(httr2::response_json(body = list(records = records)))
        }

        result <- c(
          list(uids = as.list(ids)),
          stats::setNames(lapply(ids, function(id) list(uid = id)), ids)
        )
        httr2::response_json(body = list(result = result))
      }
    )

    pmcids <- paste0("PMC", 1000001:1000201)
    testthat::expect_identical(
      id_exists(pmcids, type = "pmcid"),
      rep(TRUE, 201L)
    )
    testthat::expect_identical(lengths(sent), c(200L, 1L))
    testthat::expect_identical(unlist(sent), pmcids)

    sent <- list()
    pmids <- as.character(30000001:30000201)
    testthat::expect_identical(
      id_exists(pmids, type = "pmid"),
      rep(TRUE, 201L)
    )
    testthat::expect_identical(lengths(sent), c(200L, 1L))
    testthat::expect_identical(unlist(sent), pmids)
  }
)


testthat::test_that(
  "DOI to PMID searches NCBI in chunks of 50 DOIs, each throttled (B3, B16)",
  {
    throttle <- local_no_throttle()
    dois <- sprintf("10.1000/test.%d", 1:51)
    pmids <- as.character(40000001:40000051)
    searched <- list()

    httr2::local_mocked_responses(
      function(req) {
        query <- httr2::url_parse(req$url)$query

        if (grepl("esearch", req$url, fixed = TRUE)) {
          terms <- regmatches(
            query$term,
            gregexpr("\"[^\"]+\"\\[DOI\\]", query$term)
          )[[1L]]
          found <- sub("^\"(.*)\"\\[DOI\\]$", "\\1", terms)
          searched[[length(searched) + 1L]] <<- found
          idlist <- as.list(pmids[match(found, dois)])
          body <- list(esearchresult = list(idlist = idlist))
          return(httr2::response_json(body = body))
        }

        ids <- strsplit(query$id, ",", fixed = TRUE)[[1L]]
        records <- lapply(
          ids,
          function(id) {
            doi <- dois[match(id, pmids)]
            list(uid = id, articleids = list(list(idtype = "doi", value = doi)))
          }
        )
        result <- c(list(uids = as.list(ids)), stats::setNames(records, ids))
        httr2::response_json(body = list(result = result))
      }
    )

    out <- id_convert(dois, to = "pmid", from = "doi", provider = "ncbi")

    testthat::expect_identical(out, pmids)
    testthat::expect_identical(lengths(searched), c(50L, 1L))
    testthat::expect_identical(throttle$services, rep("ncbi", 4L))
  }
)


testthat::test_that(
  "a request NCBI turns away with HTTP 429 gets its answer on the second try",
  {
    calls <- local_fake_services(busy = "ncbi")
    waits <- numeric()

    testthat::local_mocked_bindings(
      .scholidonline_http_retry_sleep = function(seconds) {
        waits <<- c(waits, seconds)
        invisible(NULL)
      }
    )

    # On fast networks, NCBI answered the fourth of four requests 0.34
    # seconds apart with HTTP 429, and the whole chunk of up to 200 PMIDs
    # in it gave NA.
    testthat::expect_no_warning(
      out <- id_convert(
        fake_articles$pmid[1:2],
        to = "doi",
        provider = "ncbi"
      )
    )

    testthat::expect_identical(out, fake_articles$doi[1:2])
    testthat::expect_identical(waits, 2)
    testthat::expect_length(calls$urls, 2L)
    testthat::expect_identical(calls$urls[[1L]], calls$urls[[2L]])
  }
)
