library(httr2)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(tibble)
library(stringr)
library(tidyr)
library(countrycode)


# GDELT DOC 2.0 query operators and observed behaviour
# ---------------------------------------------------------------------------
# "..."          Exact phrase                      "strategic partnership"
# OR             Either term                       China OR Chinese
# -              Exclude a term                    Bolivia -Peru
# sourcelang:    Original language of the article  sourcelang:spanish
# sourcecountry: Country where the outlet is based sourcecountry:bolivia
# domain:        Particular website                domain:reuters.com
#
# Observations (verified against the live API):
# * Bare space-separated terms are NOT strict-AND. GDELT does loose relevance
#   matching, so "Cerimedo Bolivia" returns the same set as "Cerimedo" alone.
#   Even "Cerimedo" alone returns some off-topic hits, so relevance must be
#   filtered downstream (see the two-stage Bolivia/Cerimedo filter below).
# * Do NOT use Google-style grouping of quoted phrases, e.g.
#   ("Cerimedo" OR "fernando cerimedo") Bolivia
#   That construct collapses the result set to a single unrelated article.
# * sourcecountry: is a strict filter but returns 0 for this topic: there are
#   no Bolivia-registered outlets covering Cerimedo, only international ones
#   (elciudadano.com, wsws.org, peoplesworld.org, riotimesonline.com, ...).
# * A query can legitimately return 0 articles; handle that before parsing.
# * Time window matters more than anything else here. For "Cerimedo" the last
#   7d and 30d both return essentially nothing (1 hit, an unrelated wsws.org
#   story), yet 3m returns 23. The coverage burst is 2026-08-27 to 2026-11-23,
#   clustered around the Aug arrest and the Oct visa revocations. Check the
#   window before concluding a topic has no coverage.
# * A healthy endpoint still returns normal volumes on other queries: "Bolivia"
#   over 1d returned 101 articles in the same session. Use a control query like
#   that before blaming the query itself.
# * Headlines are a poor relevance signal. Six of the 23 Cerimedo hits never
#   name him in the title or url (wsws.org "Madrid Forum" and "Class struggle
#   across Latin America", nakedcapitalism's Lula piece, elciudadano's Kast
#   piece, ...) but discuss him at length in the prose. Hence the two-stage
#   filter below: cheap title/url screen, then fetch and grep the article body.
# * The body check greps raw HTML, so a match can come from a <meta keywords>
#   tag, sidebar or related-links block rather than the article itself. Parse
#   out the prose if precision starts to matter.
# * Rate limiting is the main practical constraint. GDELT 429s aggressively
#   after a few requests (the retry block below is tuned for this) and one run
#   in development still exhausted all 6 tries and failed with
#   "HTTP 429 Too Many Requests". Space out runs; do not loop over queries.
# * Expect duplicates. Outlets republish the same story on consecutive days
#   (elciudadano.com) and the API occasionally returns the same article twice
#   (peoplesworld.org). Deduplicate on url before counting anything.
# * Local gotcha: printing tibbles in this session errors with a utf8.dll
#   "blocked by Application Control policy" load failure. Printing as a plain
#   data.frame works around it; the data itself is unaffected.

query <- "Cerimedo"

response <- request(
  "https://api.gdeltproject.org/api/v2/doc/doc"
) |>
  req_url_query(
    query = query,
    mode = "ArtList",
    format = "json",
    maxrecords = 250,
    # Coverage of this topic clusters Aug-Oct 2026; 7d/30d both return
    # essentially nothing, so reach back far enough to capture the burst
    timespan = "3m",
    sort = "DateDesc"
  ) |>
  req_user_agent("R GDELT media-framing research pipeline") |>
  # GDELT can be slow to respond; allow up to 90s
  req_timeout(90) |>
  # GDELT allows roughly one request every 5 seconds per IP
  req_throttle(rate = 10 / 60, realm = "api.gdeltproject.org") |>
  # Wait and retry on rate limits (429), transient server errors,
  # and connection timeouts. Back off exponentially (15s, 30s, 60s,
  # capped at 60s) because GDELT's 429 blocks can last well over a minute.
  req_retry(
    max_tries = 6,
    is_transient = \(resp) {
      resp_status(resp) %in% c(429, 500, 502, 503, 504)
    },
    retry_on_failure = TRUE,
    backoff = \(attempt) min(60, 15 * 2^(attempt - 1)),
    after = \(resp) {
      # Honour GDELT's Retry-After header; NA falls back to backoff()
      secs <- resp_header(resp, "Retry-After")
      if (is.null(secs)) NA_real_ else as.numeric(secs)
    }
  ) |>
  req_perform()

resp_check_status(response)

gdelt_data <- fromJSON(
  resp_body_string(response),
  flatten = TRUE
)

# GDELT relevance is loose, and some genuine Cerimedo stories never name him in
# the headline (e.g. wsws.org's "Madrid Forum" and "Class struggle across Latin
# America" pieces). For hits that fail the title/url screen, fetch the article
# and check its text. Caveat: this greps raw HTML, so a hit may come from a tag
# list, sidebar or related-links block rather than the prose.
mentions_cerimedo <- function(url) {
  txt <- tryCatch(
    request(url) |>
      req_user_agent("R GDELT media-framing research pipeline") |>
      req_timeout(30) |>
      req_perform() |>
      resp_body_string(),
    error = \(e) NA_character_
  )
  if (is.na(txt)) return(NA)
  grepl("cerimedo", txt, ignore.case = TRUE)
}

# Empty-result guard: .$articles is NULL when the query returns no hits
articles <- gdelt_data$articles
if (is.null(articles) || length(articles) == 0) {
  message("No articles returned for query: ", query)
  articles <- tibble()
} else {
  articles <- as_tibble(articles)

  # Stage 1: cheap screen on title and url
  keep <- grepl("bolivia", articles$title, ignore.case = TRUE) |
    grepl("bolivia", articles$url, ignore.case = TRUE) |
    grepl("cerimedo", articles$title, ignore.case = TRUE) |
    grepl("cerimedo", articles$url, ignore.case = TRUE)

  # Stage 2: read the body of anything the screen missed
  if (any(!keep)) {
    body_keep <- vapply(articles$url[!keep], mentions_cerimedo, logical(1), USE.NAMES = FALSE)
    if (anyNA(body_keep)) {
      message(sum(is.na(body_keep)), " article(s) could not be fetched; dropped")
      body_keep[is.na(body_keep)] <- FALSE
    }
    keep[!keep] <- body_keep
  }

  articles <- articles[keep, ]
}

View(articles)
