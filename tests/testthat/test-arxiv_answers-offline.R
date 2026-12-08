# arXiv answers through the exported functions. The records were captured
# from the arXiv API on 2026-12-08 (id_list 2101.00001 to 2101.00012), cut
# down to the fields scholidonline reads, in the order arXiv listed them.


arxiv_2101 <- data.frame(
  id = c(
    "2101.00004v1", "2101.00001v1", "2101.00002v2", "2101.00008v1",
    "2101.00012v1", "2101.00006v3", "2101.00005v1", "2101.00003v1",
    "2101.00010v2", "2101.00011v3", "2101.00007v5", "2101.00009v3"
  ),
  published = c(
    "2020-12-28T22:28:44Z", "2021-01-04T18:12:28Z", "2020-12-28T20:44:17Z",
    "2020-12-30T09:41:19Z", "2020-12-31T18:55:44Z", "2020-12-29T22:57:30Z",
    "2020-12-29T18:16:45Z", "2020-12-28T22:08:20Z", "2020-12-30T20:40:48Z",
    "2020-12-30T21:06:52Z", "2020-12-30T00:25:44Z", "2020-12-30T19:46:57Z"
  ),
  title = c(
    paste(
      "Deep Unsupervised Identification of Selected SNPs between Adapted",
      "Populations on Pool-seq Data"
    ),
    "Etat de l'art sur l'application des bandits multi-bras",
    "Automatic-differentiated Physics-Informed Echo State Network (API-ESN)",
    "Explainability Matters: Backdoor Attacks on Medical Imaging",
    "Encoding sinusoidal functions in hybrid automata formalism",
    paste(
      "Periodic orbit evaluation of a spectral statistic of quantum graphs",
      "without the semiclassical limit"
    ),
    "Mixed Neumann-Fourier expressions for solving integral equations",
    "Yet another argument in favour of NP=CoNP",
    "UnNatural Language Inference",
    paste(
      "Challenges and Advances in Modeling of the Solar Atmosphere: A White",
      "Paper of Findings and Recommendations"
    ),
    "SEH: Size Estimate Hedging for Single-Server Queues",
    "Adversarial Estimation of Riesz Representers"
  ),
  doi = c(
    NA, NA, NA, NA, NA, "10.1209/0295-5075/ac6ae2", NA, NA, NA, NA,
    "10.1007/978-3-030-85172-9_9", NA
  ),
  stringsAsFactors = FALSE
)


# Answers like the arXiv API: the requested records in arXiv's order, at
# most `max_results` of them, which is 10 when the request doesn't say.
# Returns an environment whose `urls` element lists the requests.
local_arxiv_2101 <- function(env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$urls <- character()

  local_no_throttle(env = env)

  httr2::local_mocked_responses(
    function(req) {
      calls$urls <- c(calls$urls, req$url)
      query <- fake_query(req$url)
      ids <- strsplit(query$id_list, ",", fixed = TRUE)[[1]]
      max_results <- if (is.null(query$max_results)) {
        10L
      } else {
        as.integer(query$max_results)
      }

      found <- arxiv_2101[sub("v[0-9]+$", "", arxiv_2101$id) %in% ids, ]
      shown <- utils::head(found, max_results)
      entries <- sprintf(
        paste0(
          "<entry>\n<id>http://arxiv.org/abs/%s</id>\n",
          "<title>%s</title>\n<published>%s</published>\n%s</entry>"
        ),
        shown$id,
        shown$title,
        shown$published,
        ifelse(
          is.na(shown$doi),
          "",
          paste0("<arxiv:doi>", shown$doi, "</arxiv:doi>\n")
        )
      )

      body <- paste0(
        "<?xml version='1.0' encoding='UTF-8'?>\n",
        "<feed xmlns:opensearch=\"http://a9.com/-/spec/opensearch/1.1/\" ",
        "xmlns:arxiv=\"http://arxiv.org/schemas/atom\" ",
        "xmlns=\"http://www.w3.org/2005/Atom\">\n",
        "<opensearch:totalResults>", nrow(found),
        "</opensearch:totalResults>\n",
        paste(entries, collapse = "\n"),
        "\n</feed>"
      )

      httr2::response(
        status_code = 200L,
        headers = list(`Content-Type` = "application/atom+xml"),
        body = charToRaw(body)
      )
    },
    env = env
  )

  calls
}


testthat::test_that(
  "arXiv answers every identifier of a batch of more than 10 (B2)",
  {
    calls <- local_arxiv_2101()
    ids <- sprintf("2101.%05d", 1:12)
    rec <- arxiv_2101[match(ids, sub("v[0-9]+$", "", arxiv_2101$id)), ]

    testthat::expect_identical(
      id_exists(ids, type = "arxiv"),
      rep(TRUE, 12L)
    )

    meta <- id_metadata(ids, type = "arxiv")
    testthat::expect_identical(meta$title, rec$title)
    testthat::expect_identical(
      meta$year,
      as.integer(substr(rec$published, 1L, 4L))
    )

    links <- id_links(ids, type = "arxiv")
    testthat::expect_identical(links$query, c("2101.00006", "2101.00007"))
    testthat::expect_identical(
      links$linked_id,
      c("10.1209/0295-5075/ac6ae2", "10.1007/978-3-030-85172-9_9")
    )

    testthat::expect_length(calls$urls, 3L)
    testthat::expect_true(all(endsWith(calls$urls, "&max_results=12")))
  }
)
