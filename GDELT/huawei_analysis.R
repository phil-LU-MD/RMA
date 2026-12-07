# Huawei in GDELT — reframed analysis
# ---------------------------------------------------------------------------
# Data: data/huawei_gkg_raw.rds, pulled from gdelt-bq.gdeltv2.gkg_partitioned
# for 2026-06-01..2026-12-03, articles whose V2Organizations contains "Huawei"
# and that geolocate to at least one South American country.
#
# IMPORTANT CAVEAT (established during exploration): this corpus is ~99%
# Chinese-language tech/finance press (163.com, sina, eastmoney, ...) plus
# global wires; genuine Latin American outlets are ~0.8% (all Brazil) and the
# GKG geolocation field is contaminated (91% of articles are tagged "Chile",
# an artefact of Chinese tech articles). So this analyses how *GDELT's Huawei
# coverage* is framed, NOT Latin American government discourse, and the map is
# a diagnostic of coverage, not of domestic presence.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(purrr)
  library(ggplot2); library(igraph); library(ggraph); library(maps); library(scales)
  library(tidygraph); library(forcats); library(patchwork)
})

dir.create("export", showWarnings = FALSE)
hu <- readRDS("data/huawei_gkg_raw.rds")

# ---- 1. Parse article-level fields -----------------------------------------
split_codes <- function(x) {
  if (is.na(x) || x == "") return(character(0))
  p <- strsplit(x, ";", fixed = TRUE)[[1]]
  p <- sub(",[0-9]+$", "", p)
  p[nzchar(p)]
}

hu <- hu |>
  mutate(
    id     = GKGRECORDID,
    date   = as.Date(substr(GKGRECORDID, 1, 8), format = "%Y%m%d"),
    month  = as.Date(format(date, "%Y-%m-01")),
    source = tolower(sub("^www\\.", "", SourceCommonName)),
    tone   = as.numeric(sub(",.*$", "", V2Tone)),
    sentiment = factor(case_when(tone > 1 ~ "Positive", tone < -1 ~ "Critical",
                                 TRUE ~ "Neutral"),
                       levels = c("Positive", "Neutral", "Critical"))
  )

theme_l <- hu |> transmute(id, theme = purrr::map(V2Themes, split_codes)) |>
  unnest_longer(theme) |> distinct(id, theme)
org_l <- hu |> transmute(id, org = purrr::map(V2Organizations, split_codes)) |>
  unnest_longer(org) |> mutate(org = str_squish(org)) |>
  filter(nzchar(org)) |> distinct(id, org)

# ---- 2. Presence by country (first overall location) -----------------------
sa_fips <- c(AR="Argentina", BL="Bolivia", BR="Brazil", CI="Chile", CO="Colombia",
             EC="Ecuador", GY="Guyana", PA="Paraguay", PE="Peru", NS="Suriname",
             UY="Uruguay", VE="Venezuela", FG="French Guiana")

parse_locs <- function(x) {
  if (is.na(x) || x == "") return(tibble(cc = character(), off = numeric()))
  z <- strsplit(x, ";", fixed = TRUE)[[1]]; f <- strsplit(z, "#", fixed = TRUE)
  tibble(
    cc  = vapply(f, \(k) if (length(k) >= 3) k[3] else NA_character_, ""),
    off = vapply(f, \(k) if (length(k) >= 9) suppressWarnings(as.numeric(k[9])) else NA_real_, NA_real_)
  ) |> filter(!is.na(off)) |> distinct(cc, .keep_all = TRUE)
}

loc_all <- hu |> transmute(id, loc = purrr::map(V2Locations, parse_locs)) |> unnest(loc)
first_overall <- loc_all |> group_by(id) |> slice_min(off, n = 1, with_ties = FALSE) |>
  ungroup() |> distinct(id, cc = cc)

presence <- first_overall |>
  filter(cc %in% names(sa_fips)) |>
  count(cc, name = "articles") |>
  mutate(country = sa_fips[cc]) |>
  right_join(tibble(cc = names(sa_fips), country = sa_fips), by = c("cc", "country")) |>
  mutate(articles = coalesce(articles, 0L)) |>
  arrange(desc(articles))
write.csv(presence |> select(country, cc, articles), "export/huawei_presence.csv", row.names = FALSE)
print(presence)

# South America choropleth (Chile greyed: geocoding artefact)
sa_world <- map_data("world")
sa_map <- sa_world |> filter(region %in% sa_fips) |>
  left_join(presence |> select(region = country, articles), by = "region") |>
  mutate(plot_val = if_else(region == "Chile", NA_character_,
                            as.character(cut(articles, breaks = c(-1, 0, 19, 49, 199, Inf),
                                             labels = c("0", "1-19", "20-49", "50-199", "200+"))))) |>
  mutate(plot_val = factor(plot_val, levels = c("0", "1-19", "20-49", "50-199", "200+")))

map_plot <- ggplot(sa_map, aes(long, lat, group = group, fill = plot_val)) +
  geom_polygon(colour = "white", linewidth = 0.3) +
  coord_quickmap(xlim = c(-82, -34), ylim = c(-56, 13)) +
  scale_fill_brewer(palette = "Blues", na.value = "grey85", name = "articles") +
  labs(title = "Huawei mentions in the press",
       subtitle = "Articles whose first location is each country, Jun-Dec 2026") +
  theme_void(base_size = 11) +
  theme(legend.position = "right",
        plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 8, colour = "grey35"))
ggsave("export/huawei_presence_map.png", map_plot, width = 7, height = 6.5, dpi = 300, bg = "white")

# ---- 3. Five-category discourse framing ------------------------------------
# Coarse rule-based mapping of GDELT theme codes -> category (first match wins).
cat_rules <- list(
  "Security concerns" = "CYBER_ATTACK|ICT_SECURITY|DATA_SECURITY|SECURITY_SERVICES|SECURITY_ARCHITECTURE|NATIONAL_PROTECTION_AND_SECURITY|NATIONAL_SECURITY|SURVEIL|ESPIONAGE",
  "Political pressure" = "SANCTIONS|EMBARGO|FRAGILITY_CONFLICT|EPU_CATS_TRADE_POLICY|EPU_CATS_NATIONAL_SECURITY|TRADE_POLICY_AND_INTEGRATION|GEOPOLIT|RIVAL",
  "Autonomy"          = "SOVEREIGNTY|SELF_RELIAN|AUTONOM|NATIONALIST",
  "Cooperation"       = "ALLIANCE|SOC_ECONCOOP|PUBLIC_PRIVATE_PARTNERSHIP|ECON_DEVELOPMENTORGS",
  "Economic"          = "TRADE|INVEST|FDI|JOBS|STOCKMARKET|ECON_|EPU_POLICY|EPU_ECONOMY|ICT_INFRASTRUCTURE|TELECOM|BROADBAND|NETWORK|INFRASTRUCTURE|BUSINESS|MARKET|EXPORT|IMPORT|PRICE|WB_667|WB_286|WB_135|WB_1803|WB_672|WB_2368|WB_698"
)
cat_levels <- c("Cooperation", "Economic", "Security concerns", "Political pressure", "Autonomy")
# Compiled once and applied as a single pass per category (first match wins,
# in the order of cat_rules): ~590k unique themes, so a per-theme loop is slow.
cat_res <- lapply(cat_rules, regex)
assign_cats <- function(theme) {
  out <- rep(NA_character_, length(theme))
  for (cat in names(cat_res)) {
    hit <- is.na(out) & str_detect(theme, cat_res[[cat]])
    out[hit] <- cat
  }
  out
}
theme_l <- theme_l |> mutate(category = assign_cats(theme))
art_cats <- theme_l |> filter(!is.na(category)) |> distinct(id, category)

# dominant category per article by salience priority
priority <- c("Security concerns", "Political pressure", "Autonomy", "Cooperation", "Economic")
dominant <- art_cats |>
  mutate(rank = match(category, priority)) |>
  group_by(id) |> slice_min(rank, n = 1, with_ties = FALSE) |> ungroup() |>
  select(id, dominant = category)

hu <- hu |> left_join(dominant, by = "id") |>
  mutate(dominant = factor(coalesce(dominant, "Other"), levels = c(cat_levels, "Other")))

cat("articles with any category:", sum(hu$dominant != "Other"), "of", nrow(hu), "\n")
print(count(hu, dominant, sort = TRUE))
print(count(hu, sentiment))

cat_cols <- c("Cooperation" = "#1B9E77", "Economic" = "#377EB8",
              "Security concerns" = "#D95F02", "Political pressure" = "#7570B3",
              "Autonomy" = "#E7298A", "Other" = "#CCCCCC")

# (a) overall framing share (dominant)
frame_bar <- hu |> count(dominant) |> mutate(share = n / sum(n)) |>
  ggplot(aes(y = fct_rev(dominant), x = share, fill = dominant)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = percent(share, accuracy = 0.1)), hjust = -0.1, size = 3.2) +
  geom_vline(xintercept = 0, colour = "black", linewidth = 0.55) +
  scale_fill_manual(values = cat_cols) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, .15))) +
  labs(title = "How Huawei is framed in GDELT coverage",
       subtitle = "Jun-Dec 2026",
       x = "share of articles", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), plot.title = element_text(face = "bold"))
ggsave("export/huawei_framing_overall.png", frame_bar, width = 7.5, height = 4, dpi = 300, bg = "white")

# (b) non-exclusive prevalence
prevalence <- art_cats |> count(category) |>
  mutate(share = n / nrow(hu), category = factor(category, levels = cat_levels))
prev_plot <- ggplot(prevalence, aes(y = fct_rev(category), x = share, fill = category)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0(percent(share, accuracy = 0.1), "  (n=", comma(n), ")")),
            hjust = -0.05, size = 3.1) +
  scale_fill_manual(values = cat_cols) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, .3))) +
  labs(title = "Framing prevalence (non-exclusive)",
       subtitle = "Share of articles with at least one theme from each category, Jun-Dec 2026",
       x = "share of all articles", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), plot.title = element_text(face = "bold"))
ggsave("export/huawei_framing_prevalence.png", prev_plot, width = 7.5, height = 4, dpi = 300, bg = "white")

# (c) sentiment composition within each category
sent_by_cat <- hu |> filter(dominant != "Other") |> count(dominant, sentiment) |>
  group_by(dominant) |> mutate(share = n / sum(n)) |> ungroup()
sent_plot <- ggplot(sent_by_cat, aes(x = fct_rev(dominant), y = share, fill = sentiment)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  scale_fill_manual(values = c(Positive = "#3B7EA1", Neutral = "#BDBDBD", Critical = "#C0392B")) +
  coord_flip() +
  labs(title = "Tone within each framing category",
       subtitle = "Positive = GDELT tone > 1, Critical < -1, else Neutral",
       x = NULL, y = "share of articles", fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold"))
ggsave("export/huawei_sentiment_by_category.png", sent_plot, width = 7.5, height = 4, dpi = 300, bg = "white")

# (d) monthly stacked area of framing composition (whole corpus)
monthly <- hu |> count(month, dominant) |> group_by(month) |>
  mutate(share = n / sum(n)) |> ungroup()
area_plot <- ggplot(monthly, aes(x = month, y = share, fill = dominant)) +
  geom_area(position = "stack", colour = NA) +
  scale_fill_manual(values = cat_cols) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  scale_x_date(date_labels = "%b\n%Y", date_breaks = "1 month", expand = c(0, 0)) +
  labs(title = "Evolution of framing over time",
       subtitle = "Monthly share of articles by dominant category (whole corpus; Dec 2026 partial to 3 Dec)",
       x = NULL, y = "share of articles", fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "right", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"))
ggsave("export/huawei_framing_over_time.png", area_plot, width = 8, height = 4.5, dpi = 300, bg = "white")

# ---- 4. Network: Huawei <-> themes and organisations -----------------------
# Curated, Huawei-relevant themes with readable labels.
theme_lab <- c(
  WB_667_ICT_INFRASTRUCTURE                        = "ICT infrastructure",
  WB_669_SOFTWARE_INFRASTRUCTURE                   = "Software infrastructure",
  WB_670_ICT_SECURITY                              = "ICT security",
  WB_286_TELECOMMUNICATIONS_AND_BROADBAND_ACCESS   = "Telecom & broadband",
  WB_672_NETWORK_MANAGEMENT                        = "Network management",
  WB_2368_SMART_NETWORKS                           = "Smart networks",
  WB_698_TRADE                                     = "Trade",
  WB_863_FDI_SPILLOVERS                            = "FDI spillovers",
  WB_718_PUBLIC_INVESTMENT_MANAGEMENT              = "Public investment",
  WB_2670_JOBS                                     = "Jobs",
  ECON_STOCKMARKET                                 = "Stock market",
  ALLIANCE                                         = "Alliance",
  CYBER_ATTACK                                     = "Cyber attack",
  SANCTIONS                                        = "Sanctions",
  SOVEREIGNTY                                      = "Sovereignty",
  WB_2432_FRAGILITY_CONFLICT_AND_VIOLENCE          = "Fragility & conflict",
  WB_2575_TRADE_POLICY_AND_INVESTMENT_AGREEMENTS   = "Trade & investment agrmts"
)
et <- theme_l |> filter(theme %in% names(theme_lab)) |> count(theme, name = "w") |>
  mutate(label = factor(theme_lab[theme], levels = theme_lab)) |> arrange(label)

orgs_keep <- c("United States","Samsung","Google","Microsoft","Xinhua News Agency","Reuters",
               "Associated Press","Lenovo","Intel","Nvidia","Toyota","BMW","Citic","Nasdaq",
               "Department Of Commerce")
eo <- org_l |> filter(org %in% orgs_keep) |> count(org, name = "w")

nodes <- bind_rows(
  tibble(name = "Huawei", type = "Huawei", w = max(c(et$w, eo$w)) * 0.85),
  tibble(name = as.character(et$label), type = "Theme", w = et$w),
  tibble(name = eo$org, type = "Organisation", w = eo$w))
edges <- bind_rows(
  tibble(from = "Huawei", to = as.character(et$label), weight = et$w),
  tibble(from = "Huawei", to = eo$org, weight = eo$w))

nt <- nrow(et); no <- nrow(eo)
ang_t <- seq(pi/2 + 0.12, 3*pi/2 - 0.12, length.out = nt)
ang_o <- seq(-pi/2 + 0.12, pi/2 - 0.12, length.out = no)
lay <- bind_rows(
  tibble(name = "Huawei", x = 0, y = 0),
  tibble(name = as.character(et$label), x = cos(ang_t), y = sin(ang_t)),
  tibble(name = eo$org, x = cos(ang_o), y = sin(ang_o)))
g <- tbl_graph(nodes = nodes, edges = edges, directed = FALSE)
V(g)$x <- lay$x[match(V(g)$name, lay$name)]; V(g)$y <- lay$y[match(V(g)$name, lay$name)]
type_cols <- c(Huawei = "#B2182B", Theme = "#2166AC", Organisation = "#1B9E77")

net_plot <- ggraph(g, layout = "manual", x = V(g)$x, y = V(g)$y) +
  geom_edge_link(aes(width = weight), colour = "grey75", alpha = 0.6, show.legend = FALSE) +
  scale_edge_width(range = c(0.3, 3.2)) +
  geom_node_point(aes(colour = type, size = w)) +
  scale_colour_manual(values = type_cols, name = NULL) +
  scale_size_continuous(range = c(2, 11), guide = "none") +
  geom_node_text(aes(label = name,
                     hjust = ifelse(x < -0.05, 1, ifelse(x > 0.05, 0, 0.5)),
                     vjust = ifelse(abs(x) < 0.05, ifelse(y > 0, -0.9, 1.5), 0.5)),
                 size = 3.1) +
  coord_equal(clip = "off", xlim = c(-1.35, 1.35)) +
  labs(title = "Huawei network: co-occurring themes and organisations",
       subtitle = "Edge width = number of co-occurring articles; GDELT Huawei coverage, Jun-Dec 2026") +
  theme_void(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(size = 8, colour = "grey35"),
        plot.margin = margin(10, 70, 10, 70))
ggsave("export/huawei_network.png", net_plot, width = 11, height = 8.5, dpi = 300, bg = "white")

# ---- 5. Argentina over time ------------------------------------------------
# Same five-category scheme as above, but for one country over two years.
#
# Data: BigQuery gdelt-bq.gdeltv2.gkg_partitioned, 2025-01-01..2026-12-03,
# articles whose V2Organizations contains "Huawei" and V2Locations contains
# "#AR#". Cached to data/huawei_argentina_gkg.rds (~350 GB scan, run once).
#
#   library(bigrquery); bq_auth()
#   sql <- "
#   SELECT GKGRECORDID, SourceCommonName, V2Tone, V2Themes, V2Locations, V2Organizations
#   FROM `gdelt-bq.gdeltv2.gkg_partitioned`
#   WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2025-01-01') AND TIMESTAMP('2026-12-03')
#     AND V2Organizations LIKE '%Huawei%'
#     AND V2Locations LIKE '%#AR#%'"
#   hu_ar <- bq_table_download(bq_project_query("helical-sled-345619", sql))
#   saveRDS(hu_ar, "data/huawei_argentina_gkg.rds")
#
# CAVEAT: the GKG location field is weakly tied to the story. Of 956
# Argentina-tagged articles only 107 have Argentina as the first location, and
# none come from Argentine outlets (top sources: 163.com, sina.com.cn, baidu,
# prnewswire, brasil247). So this chart is "how GDELT's Huawei coverage that
# mentions Argentina is framed", NOT how Argentine media frame Huawei. Argentina
# is a mention, not the dateline.
#
# A DOC API pull restricted to Argentine outlets ("huawei sourcecountry:AR",
# 2025-01-01..2026-12-03) returns 2 articles, both from argentinastar.com and
# both syndicated Chinese wire copy. The control query "milei sourcecountry:AR"
# returns results, so the filter works: there is simply no Argentine-outlet
# Huawei corpus to frame. Read it as a coverage artefact.

hu_ar <- readRDS("data/huawei_argentina_gkg.rds") |>
  mutate(
    id     = GKGRECORDID,
    date   = as.Date(substr(GKGRECORDID, 1, 8), format = "%Y%m%d"),
    month  = as.Date(format(date, "%Y-%m-01")),
    source = tolower(sub("^www\\.", "", SourceCommonName)),
    tone   = as.numeric(sub(",.*$", "", V2Tone))
  ) |>
  # December 2026 is partial (to the 3rd); drop it from the trend
  filter(month < as.Date("2026-12-01"))

theme_ar <- hu_ar |> transmute(id, theme = purrr::map(V2Themes, split_codes)) |>
  unnest_longer(theme) |> distinct(id, theme) |>
  mutate(category = assign_cats(theme))
art_cats_ar <- theme_ar |> filter(!is.na(category)) |> distinct(id, category)

dominant_ar <- art_cats_ar |>
  mutate(rank = match(category, priority)) |>
  group_by(id) |> slice_min(rank, n = 1, with_ties = FALSE) |> ungroup() |>
  select(id, dominant = category)

hu_ar <- hu_ar |> left_join(dominant_ar, by = "id") |>
  mutate(dominant = factor(coalesce(dominant, "Other"), levels = c(cat_levels, "Other")))

# Smoothed monthly composition: ~35 Argentina articles a month, so a single
# month's share is very noisy (±7-10 pp). Each point pools the month with its
# two neighbours; with ~100 articles per window the shares are stable enough.
ar_months <- seq(min(hu_ar$month), max(hu_ar$month), by = "1 month")

ar_roll <- purrr::map(ar_months, \(m) {
  hu_ar |> filter(month >= m - 31, month <= m + 31) |>
    count(dominant) |> mutate(month = m, n_window = sum(n), share = n / sum(n))
}) |> list_rbind() |>
  # a category with no articles in a window needs an explicit zero: with a
  # missing row, position_stack interpolates across the gap and the stack can
  # rise above 100%
  complete(month, dominant, fill = list(n = 0L, share = 0))

cat("median articles per 3-month window:", median(unique(ar_roll$n_window), na.rm = TRUE), "\n")

# Stacked area over time + monthly volume. Direct labels instead of a legend:
# each sits inside its own band, at the month where that band is widest, so
# even the thin categories fit.
ar_last_m <- max(ar_roll$month)
x_min <- min(ar_roll$month) - 15
x_max <- ar_last_m + 20
x_breaks <- seq(as.Date("2025-01-01"), by = "3 months", length.out = 8)

# One label per band, at the month where that band is deepest, centred in it.
# Stacking runs bottom-up through the reversed factor levels, so accumulate
# in that order to find each band's midpoint.
ar_lab <- ar_roll |>
  arrange(month, desc(as.integer(dominant))) |>
  group_by(month) |>
  mutate(mid = cumsum(share) - share / 2) |>
  ungroup() |>
  group_by(dominant) |>
  slice_max(share, n = 1, with_ties = FALSE) |>
  ungroup()

lab_cols <- setNames(rep("white", length(cat_levels) + 1L), c(cat_levels, "Other"))
lab_cols["Other"] <- "grey35"

p_ar_main <- ggplot(ar_roll, aes(x = month, y = share, fill = dominant)) +
  geom_area(position = "stack", colour = NA) +
  geom_text(data = ar_lab, aes(x = month, y = mid, label = dominant, colour = dominant),
            size = 3, fontface = "bold", show.legend = FALSE) +
  scale_fill_manual(values = cat_cols, guide = "none") +
  scale_colour_manual(values = lab_cols, guide = "none") +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  scale_x_date(breaks = x_breaks, date_labels = "%b\n%Y",
               limits = c(x_min, x_max), expand = c(0, 0)) +
  labs(x = NULL, y = "share of articles") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        axis.text.x = element_blank(), axis.ticks.x = element_blank())

p_ar_n <- hu_ar |> count(month) |>
  ggplot(aes(x = month, y = n)) +
  geom_col(fill = "grey60", width = 25) +
  scale_x_date(breaks = x_breaks, date_labels = "%b\n%Y",
               limits = c(x_min, x_max), expand = c(0, 0)) +
  labs(x = NULL, y = "articles") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

ar_trend <- p_ar_main / p_ar_n + plot_layout(heights = c(3, 1)) +
  plot_annotation(
    title = "How Huawei is framed in GDELT coverage mentioning Argentina",
    subtitle = "Jan 2025 - Nov 2026",
    caption = "This is global press that mentions Argentina, not Argentine media.",
    theme = theme(plot.title = element_text(face = "bold", size = 13),
                  plot.subtitle = element_text(size = 9, colour = "grey35"),
                  plot.caption = element_text(size = 7, colour = "grey50", hjust = 0))
  )

ggsave("export/huawei_argentina_trend.png", ar_trend, width = 8, height = 5.5, dpi = 300, bg = "white")

cat("done; outputs in export/\n")
