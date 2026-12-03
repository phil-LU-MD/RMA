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

# Fixed level order so the fill colours run cooperation -> conflict.
interaction_summary <- interaction_summary |>
  mutate(event_class = factor(event_class, levels = c(
    "Verbal cooperation", "Material cooperation",
    "Verbal conflict", "Material conflict"
  )))

# Full names for the panel strips and the x axis; the codes alone are cryptic.
focal_labels <- c(
  ARG = "Argentina", BRA = "Brazil", CHL = "Chile",
  COL = "Colombia", PER = "Peru"
)
# Two lines, so the two x labels do not collide in the narrow panels.
partner_labels <- c(USA = "United\nStates", CHN = "China")

interaction_plot <- ggplot(interaction_summary, aes(x = partner, y = share, fill = event_class)) +
  geom_col(width = 0.7) +
  # One row of panels, so every panel keeps its own x labels.
  facet_wrap(~ focal_country, ncol = 5, labeller = labeller(focal_country = focal_labels)) +
  # Fine black baseline at zero.
  geom_hline(yintercept = 0, colour = "black", linewidth = 0.3) +
  scale_x_discrete(labels = partner_labels) +
  scale_y_continuous(labels = scales::label_percent()) +
  # Cool colours for cooperation, warm for conflict.
  scale_fill_manual(values = c(
    "Verbal cooperation" = "#3B7EA1",
    "Material cooperation" = "#7FB3C8",
    "Verbal conflict" = "#E8A33D",
    "Material conflict" = "#C0392B"
  )) +
  labs(
    title = "Reported interactions with the US and China",
    subtitle = "Breakdown by type of interaction, 2026 year-to-date",
    x = NULL,
    y = "Share of recorded events"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    # A title to the left of a horizontal legend gets clipped; the swatch
    # labels carry the meaning on their own.
    legend.title = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    # Narrow panels, so keep the x labels small enough to fit.
    axis.text.x = element_text(size = 8)
  ) +
  # Four labels in one row overrun an 8-inch canvas, so wrap to two.
  guides(fill = guide_legend(nrow = 2, byrow = TRUE))

dir.create("Export", showWarnings = FALSE)
ggsave("Export/interaction_summary.png", interaction_plot, width = 8, height = 5, dpi = 300)
ggsave("Export/interaction_summary.pdf", interaction_plot, width = 8, height = 5)

dbDisconnect(con)


library(dplyr)

# Top event types with France as actor 1, one week of the partitioned table.
# _PARTITIONTIME keeps the scan to those days (10 MB); without it the same
# query scans the whole stream (one unfiltered test cost ~400 GB).
french_events <- ev_tbl |>
  filter(sql("_PARTITIONTIME BETWEEN TIMESTAMP('2026-11-25') AND TIMESTAMP('2026-12-01')")) |>
  filter(Actor1CountryCode == "FRA") |>
  select(EventRootCode) |>
  count(EventRootCode) |>
  arrange(desc(n)) |>
  head(5) |>
  collect()

french_events

# CAMEO root event codes. EventRootCode comes back as a zero-padded string,
# so the names are keyed the same way.
cameo_root <- c(
  "01" = "Make public statement", "02" = "Appeal",
  "03" = "Express intent to cooperate", "04" = "Consult",
  "05" = "Engage in material cooperation", "06" = "Provide aid",
  "07" = "Yield", "08" = "Investigate", "09" = "Agree or accept",
  "10" = "Demand", "11" = "Disapprove", "12" = "Reject",
  "13" = "Threaten", "14" = "Protest", "15" = "Exhibit force posture",
  "16" = "Reduce relations", "17" = "Coerce", "18" = "Assault",
  "19" = "Fight", "20" = "Use unconventional mass violence"
)

french_events_table <- french_events |>
  mutate(Event = cameo_root[EventRootCode], .after = EventRootCode) |>
  rename(Events = n)

write.csv(french_events_table, "Export/french_events.csv", row.names = FALSE)
french_events_table

# Same table as an image, for slides and documents. gridExtra is used because
# gt/webshot need a headless browser, which is not installed here.
library(gridExtra)

table_theme <- ttheme_minimal(
  core = list(
    fg_params = list(fontsize = 16,
                     hjust = c(rep(0, 10), rep(1, 5)),
                     x = c(rep(0, 10), rep(1, 5))),
    padding = grid::unit(c(5, 4.5), "mm")
  ),
  colhead = list(
    fg_params = list(fontsize = 16, fontface = "bold",
                     hjust = c(0, 0, 1), x = c(0, 0, 1)),
    padding = grid::unit(c(5, 4.5), "mm")
  )
)

# Absolute column widths, wide enough that the longest event name is not cut off
table_grob <- tableGrob(french_events_table, rows = NULL, theme = table_theme,
                        widths = grid::unit(c(2.0, 3.7, 1.2), "in"))

table_plot <- ggplot2::ggplot() +
  ggplot2::annotation_custom(table_grob) +
  ggplot2::theme_void()

ggsave("Export/french_events_table.png", table_plot,
       width = 8, height = 2.6, dpi = 300, bg = "white")

# Argentina's partners by event count, with the tone of those events
arg_tone <- ev_tbl |>
  filter(sql("_PARTITIONTIME BETWEEN TIMESTAMP('2026-11-25') AND TIMESTAMP('2026-12-01')")) |>
  filter(Actor1CountryCode == "ARG", !is.na(Actor2CountryCode)) |>
  select(Actor2CountryCode, AvgTone) |>
  group_by(Actor2CountryCode) |>
  # no na.rm here: dbplyr passes it through to STDDEV_SAMP, which rejects it
  summarise(n = n(), mean_tone = mean(AvgTone), sd_tone = sd(AvgTone)) |>
  arrange(desc(n)) |>
  head(10) |>
  collect() |>
  mutate(
    se = sd_tone / sqrt(n),
    ci_lo = mean_tone - qt(0.975, n - 1) * se,
    ci_hi = mean_tone + qt(0.975, n - 1) * se,
    across(c(mean_tone, ci_lo, ci_hi), \(x) round(x, 2)),
    sd_tone = round(sd_tone, 1)
  ) |>
  select(Actor2CountryCode, n, mean_tone, sd_tone, ci_lo, ci_hi)

arg_tone

# Argentina partner table for the slide deck: country, event count, mean tone
tone_table <- arg_tone |>
  select(Actor2CountryCode, n, mean_tone) |>
  rename(Country = Actor2CountryCode, Events = n, `Mean tone` = mean_tone)

tone_theme <- ttheme_minimal(
  core = list(
    # fg_params are recycled column by column, so this is 10 values per column
    fg_params = list(fontsize = 13,
                     hjust = c(rep(0, 10), rep(1, 10), rep(1, 10)),
                     x = c(rep(0, 10), rep(1, 10), rep(1, 10))),
    padding = grid::unit(c(5, 2.5), "mm")
  ),
  colhead = list(
    fg_params = list(fontsize = 13, fontface = "bold",
                     hjust = c(0, 1, 1), x = c(0, 1, 1)),
    padding = grid::unit(c(5, 2.5), "mm")
  )
)

tone_grob <- tableGrob(tone_table, rows = NULL, theme = tone_theme,
                       widths = grid::unit(c(1.9, 1.3, 1.5), "in"))

tone_plot <- ggplot2::ggplot() +
  ggplot2::annotation_custom(tone_grob) +
  ggplot2::theme_void()

# 11 rows need this much height; a shorter device clips the text
ggsave("Export/arg_tone.png", tone_plot, width = 5, height = 2.85, dpi = 300, bg = "white")
       

ev_tbl |>
  filter(Actor1CountryCode == "ARG") |>
  filter(!is.na(Actor2CountryCode)) |>
  count(Actor2CountryCode, sort = TRUE) |>
  head(10)
