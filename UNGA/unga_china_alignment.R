# UNGA voting alignment with China, and its relationship to China trade
#
# Reproduces the analysis in this project from scratch. Requires internet access
# on first run to download the roll-call votes and to resolve UN document
# symbols; both are cached under import/ afterwards. Figures go to export/.
#
# Findings as of the last run
# ---------------------------
# - Voeten's vote-level file was last published in Dataverse version 31
#   (July 2023, votes through June 2023). Later versions keep only ideal points.
# - Country-specific human rights resolutions are identified from their titles
#   ("Situation of human rights in X"), with a UN Digital Library lookup for
#   sessions 71-73, whose `descr` field holds agenda-item headers rather than
#   resolution titles.
# - The set has 119 resolutions (1985-2022). Two known holes: 1997, and the
#   DPRK resolution, which does not appear in the vote data for 2016-2018.
# - China coincidence measure: 1 = same vote, 0 = opposite, 0.5 = one abstained.
#   United States 0.17, Latin America 0.35 (mean over resolutions with a China vote).
# - No evidence that a larger China trade share raises alignment. The export
#   channel is negative and marginal (-0.46, CI -0.83 to -0.08, country FE) and
#   is driven by Chile, Peru and Brazil; with year effects every estimate spans zero.

library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)

DATA_DIR <- "import"   # downloaded and cached inputs
FIG_DIR  <- "export"   # figures and other outputs
dir.create(DATA_DIR, showWarnings = FALSE)
dir.create(FIG_DIR, showWarnings = FALSE)

# Path to the Comtrade caches built by ../../UN_Comtrade/comtrade_latam.R
COMTRADE_DIR <- "../UN_Comtrade/import"


# 1. Roll-call votes -----------------------------------------------------------

# Version 31 is pinned deliberately: it is the last version that ships UNVotes.
votes_path <- file.path(DATA_DIR, "UNVotes_v31.rda")
if (!file.exists(votes_path)) {
  download.file("https://dataverse.harvard.edu/api/access/datafile/7417123",
                votes_path, mode = "wb")
}
v <- local({
  e <- new.env()
  load(votes_path, envir = e)
  e$completeVotes
})

# Vote codes: 1 yes, 2 abstain, 3 no, 8 absent, 9 not a member
stopifnot(all(v$vote %in% c(1, 2, 3, 8, 9)))

roll_calls <- v |> distinct(rcid, date, session, unres, short, descr, hr, importantvote)


# 2. Country-specific human rights resolutions ---------------------------------

# Titles of the form "Situation of human rights in <country>". Older resolutions
# ("HUMAN RIGHTS, CHILE") are not included; add a second pattern if needed.
from_title <- roll_calls |>
  filter(str_detect(descr, stringr::regex("situation of human rights in", ignore_case = TRUE))) |>
  mutate(target = descr |>
           str_remove(stringr::regex("^.*?situation of human rights in (the )?", ignore_case = TRUE)) |>
           str_remove(stringr::regex("\\s*(:|\\(|<d3>).*$")) |>
           str_remove("\".*$") |>
           str_trim())

canon <- c(
  "Islamic Republic of Iran" = "Iran",
  "Iraq" = "Iraq",
  "occupied Kuwait" = "Kuwait",
  "Kuwait under Iraqi occupation" = "Kuwait",
  "Syrian Arab Republic" = "Syria",
  "Sudan" = "Sudan",
  "Democratic Republic of the Congo" = "DR Congo",
  "Democratic People's Republic of Korea" = "North Korea",
  "Democratic People?\u00c3\u2020s Republic of Korea" = "North Korea",
  "Cuba" = "Cuba",
  "Myanmar" = "Myanmar",
  "Kosovo" = "Kosovo",
  "Turkmenistan" = "Turkmenistan",
  "Nigeria" = "Nigeria",
  "Belarus" = "Belarus",
  "Chile" = "Chile",
  "Rwanda" = "Rwanda",
  "Uzbekistan" = "Uzbekistan",
  "Autonomous Republic of Crimea and the city of Sevastopol, Ukraine" = "Ukraine (Crimea)",
  "temporarily occupied Autonomous Republic of Crimea and the city of Sevastopol, Ukraine" = "Ukraine (Crimea)",
  "Republic of Bosnia and Herzegovina, the Republic of Croatia and Yugoslavia" = "Bosnia/Croatia/Yugoslavia",
  "Bosnia and Herzegovina, the Republic of Croatia and the Federal Republic of Yugoslavia" = "Bosnia/Croatia/Yugoslavia"
)

by_title <- from_title |>
  filter(target %in% names(canon)) |>
  transmute(rcid, target = unname(canon[target]))

# In sessions 71-73 (2016-2018) `descr` holds agenda-item headers such as
# "A/71/251 68c - Human rights situations and reports of special rapporteurs"
# instead of resolution titles, so the pattern above finds nothing. Resolve the
# resolution symbols against the UN Digital Library instead.
lookup_path <- file.path(DATA_DIR, "undl_titles.rds")

norm_symbol <- function(x) {
  ifelse(grepl("^R/", x), paste0("A/RES/", sub("^R/", "", x)), x)
}

fetch_undl_title <- function(sym) {
  url <- paste0("https://digitallibrary.un.org/search?p=",
                utils::URLencode(sym, reserved = TRUE), "&of=xm&rg=1")
  xml <- tryCatch(paste(readLines(url, warn = FALSE), collapse = "\n"), error = \(e) NULL)
  if (is.null(xml)) return(NA_character_)
  field <- regmatches(xml, regexpr('<datafield tag="245".*?</datafield>', xml))
  if (length(field) == 0) return(NA_character_)
  a <- regmatches(field, regexpr('code="a">[^<]*', field))
  if (length(a) == 0) return(NA_character_)
  str_squish(sub('code="a">', "", a))
}

if (!file.exists(lookup_path)) {
  # Only human-rights agenda items are queried, to keep the crawl small
  to_lookup <- roll_calls |>
    filter(session %in% 71:73, !is.na(unres), hr == 1 | str_detect(descr, "situations and reports")) |>
    distinct(unres)
  syms <- norm_symbol(to_lookup$unres)
  message("Querying UN Digital Library for ", length(syms), " symbols ...")
  undl <- data.frame(sym = syms,
                     title = vapply(syms, fetch_undl_title, character(1), USE.NAMES = FALSE))
  saveRDS(undl, lookup_path)
}
undl <- readRDS(lookup_path)

by_symbol <- undl |>
  filter(!is.na(title), str_detect(title, stringr::regex("^Situation of human rights", ignore_case = TRUE))) |>
  mutate(target = case_when(
    str_detect(title, "Iran")    ~ "Iran",
    str_detect(title, "Syrian")  ~ "Syria",
    str_detect(title, "Crimea")  ~ "Ukraine (Crimea)",
    str_detect(title, "Myanmar") ~ "Myanmar")) |>
  filter(!is.na(target)) |>
  inner_join(roll_calls |> filter(!is.na(unres)) |> mutate(sym = norm_symbol(unres)),
             by = "sym", relationship = "many-to-many") |>
  distinct(rcid, target)

resolutions <- bind_rows(by_title, by_symbol) |>
  distinct(rcid, target) |>
  inner_join(roll_calls |> select(rcid, date, unres), by = "rcid") |>
  mutate(yr = as.integer(format(date, "%Y"))) |>
  arrange(date)

cat("Resolutions:", nrow(resolutions), "| target countries:",
    n_distinct(resolutions$target), "| years:",
    paste(range(resolutions$yr), collapse = "-"), "\n")


# 3. Alignment with China ------------------------------------------------------

china <- v |>
  filter(vote %in% 1:3, rcid %in% resolutions$rcid, Country == "CHN") |>
  select(rcid, cn = vote)

# 1 = same vote, 0 = opposite, 0.5 = one of the two abstained.
# Absences (8) and non-membership (9) are dropped, so each score is a comparison
# among members that actually cast a vote.
agree <- v |>
  filter(vote %in% 1:3, rcid %in% resolutions$rcid) |>
  select(rcid, iso3 = Country, vote) |>
  inner_join(china, by = "rcid") |>
  filter(iso3 != "CHN") |>
  mutate(score = case_when(vote == cn ~ 1, vote == 2 | cn == 2 ~ 0.5, TRUE ~ 0))

latam <- c("ARG", "BOL", "BRA", "CHL", "COL", "CRI", "CUB", "DOM", "ECU", "SLV", "GTM",
           "HTI", "HND", "MEX", "NIC", "PAN", "PRY", "PER", "URY", "VEN", "BLZ", "GUY",
           "SUR", "TTO", "JAM", "BRB", "BHS", "GRD")

agree <- agree |>
  mutate(group = case_when(iso3 %in% latam ~ "Latin America",
                           iso3 == "USA" ~ "United States",
                           TRUE ~ "Other"))

agree |>
  filter(group != "Other") |>
  group_by(group) |>
  summarise(countries = n_distinct(iso3), mean_score = mean(score), n = n(),
            .groups = "drop") |>
  print()

# Yearly averages per country
yearly <- agree |>
  left_join(distinct(resolutions, rcid, yr), by = "rcid") |>
  filter(yr >= 1992, !is.na(iso3)) |>
  group_by(group, iso3, yr) |>
  summarise(mean = mean(score), n = n(), .groups = "drop")

# One caution: the median is only ~3 resolutions per country-year, so the yearly
# series moves in coarse steps and single-resolution years are noisy.
yearly |>
  filter(group == "Latin America") |>
  ggplot(aes(yr, mean)) +
  geom_line(colour = "grey65", data = yearly |> filter(iso3 == "USA"),
            aes(yr, mean), inherit.aes = FALSE) +
  geom_line(aes(colour = group)) +
  facet_wrap(~iso3, ncol = 5) +
  scale_y_continuous(breaks = c(0, 1), limits = c(0, 1)) +
  labs(x = NULL, y = "Agreement with China (0-1)", colour = NULL) +
  theme(legend.position = "bottom", axis.text = element_text(size = 7))
ggsave(file.path(FIG_DIR, "alignment_timelines.png"), width = 9, height = 7, dpi = 150)


# 4. Trade with China ----------------------------------------------------------

# Partner-level caches written by ../../UN_Comtrade/comtrade_latam.R
trade_files <- list.files(COMTRADE_DIR, "^comtrade_[a-z]{3}_partners\\.rds$", full.names = TRUE)
stopifnot(length(trade_files) > 0)

trade_raw <- do.call(rbind, lapply(trade_files, \(f) {
  readRDS(f)[, c("reporter_iso", "ref_year", "flow_code", "partner_iso", "primary_value")]
}))
trade_raw <- trade_raw[!is.na(trade_raw$ref_year), ]

totals <- trade_raw |>
  group_by(iso3 = reporter_iso, yr = ref_year, flow_code) |>
  summarise(total = sum(primary_value, na.rm = TRUE), .groups = "drop")
to_china <- trade_raw |>
  filter(partner_iso == "CHN") |>
  group_by(iso3 = reporter_iso, yr = ref_year, flow_code) |>
  summarise(chn = sum(primary_value, na.rm = TRUE), .groups = "drop")

trade <- totals |>
  left_join(to_china, by = c("iso3", "yr", "flow_code")) |>
  pivot_wider(names_from = flow_code, values_from = c(total, chn), values_fill = 0) |>
  mutate(x_share = chn_X / total_X,   # exports to China / total exports
         m_share = chn_M / total_M)   # imports from China / total imports


# 5. Panel models --------------------------------------------------------------

panel <- yearly |>
  inner_join(trade |> select(iso3, yr, x_share, m_share), by = c("iso3", "yr")) |>
  filter(!is.na(x_share)) |>
  arrange(iso3, yr) |>
  group_by(iso3) |>
  mutate(L1x = lag(x_share, 1), L2x = lag(x_share, 2), L1m = lag(m_share, 1)) |>
  ungroup()

# Cluster-robust variance, clustered on country
cl_vcov <- function(model, cluster) {
  X <- model.matrix(model)
  e <- residuals(model)
  n <- nrow(X); k <- ncol(X)
  bread <- solve(crossprod(X))
  meat <- crossprod(rowsum(X * e, cluster))
  bread %*% meat %*% bread * (n - 1) / (n - k)
}

fe_fit <- function(var, fe = c("factor(iso3)", "factor(iso3) + factor(yr)")) {
  dat <- panel |> filter(!is.na(.data[[var]]))
  model <- lm(reformulate(c(var, fe), "mean"), data = dat)
  V <- cl_vcov(model, dat$iso3)
  b <- coef(model)[var]
  se <- sqrt(V[var, var])
  data.frame(var = var, fe = paste(fe, collapse = " + "),
             est = b, lo = b - 1.96 * se, hi = b + 1.96 * se, n = nrow(dat))
}

models <- bind_rows(
  fe_fit("x_share", "factor(iso3)"),
  fe_fit("x_share", "factor(iso3) + factor(yr)"),
  fe_fit("L1x",     "factor(iso3) + factor(yr)"),
  fe_fit("m_share", "factor(iso3)"),
  fe_fit("m_share", "factor(iso3) + factor(yr)")
) |>
  mutate(across(c(est, lo, hi), \(x) round(x, 3)))

print(models)

write.csv(models, file.path(DATA_DIR, "trade_alignment_models.csv"), row.names = FALSE)
