# GDELT Events 2.0 via Google BigQuery
# ---------------------------------------------------------------------------
# This is the *coded events* dataset (actors, event codes, Goldstein scale,
# tone, geolocation), not the DOC API article feed in gdelt.R. It lives in
# Google BigQuery as public data; you query it with SQL through bigrquery.
#
# COST: BigQuery bills by data scanned. GDELT Events is huge (hundreds of GB
# across the stream). The BigQuery sandbox gives you 1 TB of free queries per
# month, but an unfiltered SELECT over the whole table can burn a large chunk
# of that in one shot. ALWAYS:
#   1. select only the columns you need (never SELECT *),
#   2. restrict the date with _PARTITIONTIME on a *_partitioned table.
# The *_partitioned tables are split into one partition per day, so a date
# filter only scans those days.
#
# Key tables (verify names with dbListTables() after connecting):
#   gdelt-bq.gdeltv2.events                 full Events 2.0 stream (15-min)
#   gdelt-bq.gdeltv2.events_partitioned     same, partitioned by day  <- use this
#   gdelt-bq.gdeltv2.eventmentions_partitioned  one row per article mention
#   gdelt-bq.full.events                    back to 1979 (Events 1.0 + 2.0)
# ---------------------------------------------------------------------------

library(bigrquery)
library(DBI)
library(dplyr)
library(ggplot2)

# Step 1 (run ONCE, interactively, in the console):
#   bq_auth()
# A browser window opens; approve access. It caches a token for future sessions.
# If you have never used BigQuery, also create a free project at
# https://console.cloud.google.com/bigquery (the "sandbox" needs no billing)
# and copy its Project ID below.

billing <- "helical-sled-345619"  # your Google Cloud project ID

# Authenticate with a service account key (no browser). Keep the key file out
# of version control — it is a secret.
bq_auth(path = "helical-sled-345619-d374e4163e7a.json")

con <- dbConnect(
  bigquery(),
  project = "gdelt-bq",   # the public GDELT project that owns the data
  dataset = "gdeltv2",    # Events 2.0 dataset
  billing = billing       # your project pays for the query compute
)

# Step 2: confirm the table names actually present
dbListTables(con)

# Step 3: confirm the column names of a table (cheap metadata call, no scan)
dbListFields(con, "events_partitioned")

# Step 4: a cheap, partitioned query. Example: events with Bolivia as the
# action location (FIPS country code "BL") during one week. Only the listed
# columns are scanned, and the _PARTITIONTIME filter limits it to 7 days.
sql <- "
SELECT
  GLOBALEVENTID, SQLDATE, Actor1Name, Actor2Name,
  EventCode, EventRootCode, QuadClass,
  GoldsteinScale, NumMentions, NumSources, NumArticles, AvgTone,
  ActionGeo_FullName, ActionGeo_CountryCode, ActionGeo_Lat, ActionGeo_Long,
  SOURCEURL
FROM `gdelt-bq.gdeltv2.events_partitioned`
WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2026-11-01') AND TIMESTAMP('2026-11-07')
  AND ActionGeo_CountryCode = 'BL'
"

events <- dbGetQuery(con, sql)

# Printing tibbles in this session has hit a utf8.dll load error before, so
# fall back to a plain data.frame if that bites.
as.data.frame(events)

# Step 5 (alternative): same thing in dplyr syntax, auto-translated to SQL.
# Keep the _PARTITIONTIME filter so the query stays cheap.
ev_tbl <- tbl(con, "events_partitioned")

# _PARTITIONTIME is a pseudo-column dbplyr can't address by name, so pass the
# date filter as a raw SQL fragment. Keep it to stay cheap.
ev_tbl |>
  filter(sql("_PARTITIONTIME BETWEEN TIMESTAMP('2026-11-01') AND TIMESTAMP('2026-11-07')")) |>
  filter(ActionGeo_CountryCode == "BL") |>
  select(GLOBALEVENTID, SQLDATE, Actor1Name, Actor2Name,
         GoldsteinScale, AvgTone, ActionGeo_FullName) |>
  collect()

# ---------------------------------------------------------------------------
# Step 6: Latin America x (US, China) interactions, 2026 year-to-date
# ---------------------------------------------------------------------------
# Pull every root event (IsRootEvent = 1) in 2026 linking one of five Latin
# American countries to the US or China, in either direction. _PARTITIONTIME
# keeps the scan to the relevant days; SQLDATE selects events by when they
# happened. This scan was ~10 GB.
#
# Caveat: GDELT relies heavily on Western/US media, so events with the US far
# outnumber those with China. Read the shares below as "share of what got
# reported", not of all real-world interactions.

latam_codes <- c("ARG", "BRA", "CHL", "COL", "PER")
partner_codes <- c("USA", "CHN")

sql <- "
SELECT
  SQLDATE,
  Actor1Name, Actor1CountryCode, Actor1Type1Code,
  Actor2Name, Actor2CountryCode, Actor2Type1Code,
  EventCode, EventRootCode, QuadClass,
  GoldsteinScale, AvgTone,
  SOURCEURL
FROM `gdelt-bq.gdeltv2.events_partitioned`
WHERE _PARTITIONTIME >= TIMESTAMP('2026-01-01')
  AND _PARTITIONTIME <  TIMESTAMP('2026-11-26')
  AND SQLDATE >= 20260101
  AND SQLDATE <  20261126
  AND IsRootEvent = 1
  AND (
        (Actor1CountryCode IN ('ARG','BRA','CHL','COL','PER')
         AND Actor2CountryCode IN ('USA','CHN'))
     OR (Actor2CountryCode IN ('ARG','BRA','CHL','COL','PER')
         AND Actor1CountryCode IN ('USA','CHN'))
      )
"

interactions <- dbGetQuery(con, sql)

# Derive analysis variables: which Latin American country, which partner, who
# initiated, and the four-way interaction type.
interactions <- interactions |>
  mutate(
    event_date = as.Date(as.character(SQLDATE), format = "%Y%m%d"),
    month = as.Date(format(event_date, "%Y-%m-01")),
    focal_country = if_else(Actor1CountryCode %in% latam_codes,
                            Actor1CountryCode, Actor2CountryCode),
    partner = if_else(Actor1CountryCode %in% partner_codes,
                      Actor1CountryCode, Actor2CountryCode),
    direction = if_else(Actor1CountryCode %in% latam_codes,
                        "Latin America -> partner", "Partner -> Latin America"),
    event_class = case_when(
      QuadClass == 1 ~ "Verbal cooperation",
      QuadClass == 2 ~ "Material cooperation",
      QuadClass == 3 ~ "Verbal conflict",
      QuadClass == 4 ~ "Material conflict"
    )
  )

# Share of recorded events in each interaction type, by country and partner.
interaction_summary <- interactions |>
  count(focal_country, partner, event_class, name = "n_events") |>
  group_by(focal_country, partner) |>
  mutate(share = n_events / sum(n_events)) |>
  ungroup()

interaction_plot <- ggplot(interaction_summary, aes(x = partner, y = share, fill = event_class)) +
  geom_col() +
  facet_wrap(~ focal_country) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(
    title = "Reported interactions with the US and China",
    subtitle = "Breakdown by type of interaction, 2026 year-to-date",
    x = NULL,
    y = "Share of recorded events",
    fill = "Interaction type"
  ) +
  theme_minimal()

dir.create("Export", showWarnings = FALSE)
ggsave("Export/interaction_summary.png", interaction_plot, width = 8, height = 5, dpi = 300)
ggsave("Export/interaction_summary.pdf", interaction_plot, width = 8, height = 5)

dbDisconnect(con)t", showWarnings = FALSE)
ggsave("Export/interaction_summary.png", interaction_plot, width = 8, height = 5, dpi = 300)
ggsave("Export/interaction_summary.pdf", interaction_plot, width = 8, height = 5)

dbDisconnect(con)
