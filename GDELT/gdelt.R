library(httr2)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(tibble)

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
#   filtered downstream (see the Bolivia title/url filter below).
# * Do NOT use Google-style grouping of quoted phrases, e.g.
#   ("Cerimedo" OR "fernando cerimedo") Bolivia
#   That construct collapses the result set to a single unrelated article.
# * sourcecountry: is a strict filter but returns 0 for this topic: there are
#   no Bolivia-registered outlets covering Cerimedo, only international ones
#   (elciudadano.com, wsws.org, peoplesworld.org, riotimesonline.com, ...).
# * A query can legitimately return 0 articles; handle that before parsing.

query <- "Cerimedo"

response <- request(
  "https://api.gdeltproject.org/api/v2/doc/doc"
) |>
  req_url_query(
    query = query,
    mode = "ArtList",
    format = "json",
    maxrecords = 250,
    timespan = "7d",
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

# Empty-result guard: .$articles is NULL when the query returns no hits
articles <- gdelt_data$articles
if (is.null(articles) || length(articles) == 0) {
  message("No articles returned for query: ", query)
  articles <- tibble()
} else {
  # GDELT relevance is loose; keep only Bolivia-relevant hits
  articles <- as_tibble(articles) |>
    filter(
      grepl("bolivia", title, ignore.case = TRUE) |
        grepl("bolivia", url, ignore.case = TRUE)
    )
}

View(articles)
