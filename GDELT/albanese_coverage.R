# Reproduce the "Dónde se publicó" chart from
# https://x.com/jfigueres/status/2126769847610618357
# ---------------------------------------------------------------------------
# The tweet reports GDELT coverage of Costa Rica denying entry to the UN
# rapporteur Francesca Albanese, over 2026-11-26 to 2026-11-28 (three days).
# This script pulls the GDELT DOC 2.0 ArtList for that window and rebuilds the
# five figures: piece counts (CR vs. foreign), distinct outlets, countries,
# languages, and the agency-wire share, plus the two top-10 bar charts.
#
# Notes on the approach:
# * GDELT caps maxrecords at 250 per request, but the window has ~850 pieces,
#   so the three days are split into 6-hour slices (~<250 each). Slices are
#   stitched and deduplicated on url.
# * GDELT machine-translates non-English text before indexing, so the quoted
#   English phrase "Costa Rica" still matches Italian/Turkish/Greek coverage.
# * "De agencia" (agency-wire share) has no GDELT field. It is approximated
#   from domains known to be wires plus agency credits named in the headline.
#   Treat it as a floor, matching the tweet's own caveat.
# * Rate limiting is the main constraint; the retry block backs off hard.

library(httr2)
library(jsonlite)
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(patchwork)
library(bigrquery)


# --- Query settings --------------------------------------------------------
query <- '"Francesca Albanese" "Costa Rica"'
# Broader recall alternative (all Albanese coverage in the window, which in
# practice is dominated by the Costa Rica incident): query <- '"Francesca Albanese"'

start <- as.POSIXct("2026-11-26 00:00:00", tz = "UTC")
end   <- as.POSIXct("2026-11-29 00:00:00", tz = "UTC")

# 6-hour windows keep every slice under the 250-record cap
edges <- seq(start, end, by = "6 hours")
windows <- tibble(
  from = head(edges, -1),
  to   = tail(edges, -1)
)

fmt <- "%Y%m%d%H%M%S"

# One ArtList request with retry/backoff for GDELT's aggressive 429s
fetch_slice <- function(from, to) {
  request("https://api.gdeltproject.org/api/v2/doc/doc") |>
    req_url_query(
      query = query,
      mode = "ArtList",
      format = "json",
      maxrecords = 250,
      sort = "DateDesc",
      startdatetime = format(from, fmt),
      enddatetime = format(to, fmt)
    ) |>
    req_user_agent("R GDELT media-coverage reproduction") |>
    req_timeout(120) |>
    req_retry(
      max_tries = 8,
      is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503, 504),
      backoff = \(i) min(120, 20 * 2^(i - 1)),
      after = \(r) {
        s <- resp_header(r, "Retry-After")
        if (is.null(s)) NA_real_ else as.numeric(s)
      }
    ) |>
    # GDELT allows roughly one request every 5 seconds per IP
    req_throttle(rate = 12 / 60, realm = "api.gdeltproject.org") |>
    req_perform() |>
    resp_body_string()
}

# Pull each slice; tolerate empty slices (0 articles returns no `articles` key)
slices <- lapply(seq_len(nrow(windows)), function(i) {
  txt <- fetch_slice(windows$from[i], windows$to[i])
  parsed <- tryCatch(fromJSON(txt, flatten = TRUE), error = \(e) NULL)
  a <- parsed$articles
  if (is.null(a) || length(a) == 0) return(tibble())
  as_tibble(a)
})

articles <- bind_rows(slices) |>
  distinct(url, .keep_all = TRUE) |>
  mutate(
    domain = str_remove(domain, "^www\\."),
    seendate = ymd_hms(seendate, quiet = TRUE)
  )

message(nrow(articles), " unique pieces across ", n_distinct(articles$domain),
        " outlets")

# --- Classify CR vs. foreign outlets --------------------------------------
# GDELT's sourcecountry carries the outlet's country. Match Costa Rica by name;
# fall back to a .cr domain suffix for any rows with a missing country.
is_cr <- str_detect(tolower(articles$sourcecountry), "costa rica") |
  str_detect(articles$domain, "\\.cr$")

articles <- articles |>
  mutate(scope = if_else(is_cr, "Costa Rica", "Fuera de Costa Rica"))

# --- Agency-wire detection (approximate) ----------------------------------
wire_domains <- c(
  "efe.com", "afp.com", "reuters.com", "apnews.com", "ansa.it", "dpa.com",
  "europapress.es", "prensa-latina.cu", "telesurtv.net", "sputniknews.com",
  "xinhuanet.com", "acib.com", "telam.com.ar"
)
wire_credit <- "\\b(EFE|AFP|Reuters|AP|Associated Press|ANSA|DPA|Europa Press|Prensa Latina|Xinhua|Telam|Télam)\\b"

articles <- articles |>
  mutate(
    agency = str_detect(tolower(domain), paste(wire_domains, collapse = "|")) |
      str_detect(title, regex(wire_credit, ignore_case = TRUE))
  )

# --- Summary panels --------------------------------------------------------
summary_scope <- articles |>
  group_by(scope) |>
  summarise(
    piezas = n(),
    medios = n_distinct(domain),
    paises = n_distinct(sourcecountry, na.rm = TRUE),
    idiomas = n_distinct(language, na.rm = TRUE),
    pct_agencia = round(100 * mean(agency, na.rm = TRUE)),
    .groups = "drop"
  )

print(as.data.frame(summary_scope))

# --- Top CR outlets --------------------------------------------------------
# Map the main Costa Rican outlets' domains to display names; else show domain
cr_names <- c(
  "nacion.com" = "La Nación", "delfino.cr" = "Delfino.cr",
  "diarioextra.com" = "Diario Extra",
  "semanariouniversidad.com" = "Semanario Universidad",
  "semanariouniversidad.ucr.cr" = "Semanario Universidad",
  "elmundo.cr" = "El Mundo CR", "crhoy.com" = "CRHoy",
  "elfinancierocr.com" = "El Financiero", "elobservador.cr" = "El Observador",
  "teletica.com" = "Teletica", "lateja.cr" = "La Teja"
)

top_cr <- articles |>
  filter(scope == "Costa Rica") |>
  count(domain, name = "piezas") |>
  mutate(outlet = coalesce(cr_names[domain], domain)) |>
  arrange(desc(piezas)) |>
  slice_head(n = 10)

# --- Top foreign countries ------------------------------------------------
# GDELT returns country names in English; localise the common ones to Spanish
es_country <- c(
  "Italy" = "Italia", "United States" = "Estados Unidos", "Turkey" = "Turquía",
  "Greece" = "Grecia", "Brazil" = "Brasil", "France" = "Francia",
  "Israel" = "Israel", "Argentina" = "Argentina", "Mexico" = "México",
  "United Kingdom" = "Reino Unido", "Spain" = "España", "Palestine" = "Palestina",
  "Germany" = "Alemania", "Venezuela" = "Venezuela", "Chile" = "Chile",
  "Colombia" = "Colombia", "Canada" = "Canadá", "India" = "India"
)

top_countries <- articles |>
  filter(scope == "Fuera de Costa Rica") |>
  count(sourcecountry, name = "piezas") |>
  mutate(pais = coalesce(es_country[sourcecountry], sourcecountry)) |>
  arrange(desc(piezas)) |>
  slice_head(n = 12)

# --- Plots (BBC style) -----------------------------------------------------
if (!requireNamespace("bbplot", quietly = TRUE)) {
  remotes::install_github("bbc/bbplot")
}
library(bbplot)

p_cr <- ggplot(top_cr, aes(x = piezas, y = reorder(outlet, piezas))) +
  geom_col(fill = "#1D6FB8") +
  geom_text(aes(label = piezas), hjust = -0.2, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Medios costarricenses con más piezas", x = NULL, y = NULL) +
  bbc_style()

p_country <- ggplot(top_countries, aes(x = piezas, y = reorder(pais, piezas))) +
  geom_col(fill = "#E96400") +
  geom_text(aes(label = piezas), hjust = -0.2, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Países con más piezas, sin contar Costa Rica",
       caption = "Piezas publicadas del 26 al 28 de noviembre de 2026 (GDELT)",
       x = NULL, y = NULL) +
  bbc_style()

combined <- p_cr + p_country +
  plot_annotation(title = "Dónde se publicó")

dir.create("Export", showWarnings = FALSE)
ggsave("Export/albanese_coverage.png", combined,
       width = 640 / 72, height = 450 / 72, dpi = 72, bg = "white")
