library(comtradr) #https://github.com/ropensci/comtradr
library(tidyverse)
library(ggiraph)

# Key is read from the COMTRADE_PRIMARY_KEY environment variable (set in ~/.Renviron)
set_primary_comtrade_key(Sys.getenv("COMTRADE_PRIMARY_KEY"))

# ggiraph's default font set embeds the whole Liberation family (sans, serif and
# mono, ttf + woff, as base64) in every girafe() widget: ~8.4 MB of a ~8.8 MB
# file. poldev_LA.qmd inlines eight of these widgets, which pushed its rendered
# page to 75 MB and quarto render to over five minutes. Save the widget
# self-contained, then drop the data-URI @font-face blocks and add generic
# fallbacks so browsers use their own sans-serif instead.
save_widget_slim <- function(widget, file,
                             fallbacks = c(
                               "Liberation Sans"  = "Helvetica, Arial, sans-serif",
                               "Liberation Serif" = "Times, serif",
                               "Liberation Mono"  = "Menlo, monospace",
                               "Helvetica"        = "Arial, sans-serif"
                             )) {
  htmlwidgets::saveWidget(widget, file, selfcontained = TRUE)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  html <- gsub("@font-face\\s*\\{[^}]*\\}", "", html)
  for (i in seq_along(fallbacks)) {
    family <- names(fallbacks)[[i]]
    for (q in c("'", "\"")) {
      for (sep in c(": ", "=")) {
        from <- paste0("font-family", sep, q, family, q)
        to   <- paste0("font-family", sep, q, family, ", ", fallbacks[[i]], q)
        html <- gsub(from, to, html, fixed = TRUE)
      }
    }
  }
  writeLines(html, file, useBytes = TRUE)
  invisible(file)
}

latam <- c(
  "ARG", "BOL", "BRA", "CHL", "COL", "CRI", "CUB", "DOM", "ECU", "SLV",
  "GTM", "HND", "MEX", "NIC", "PAN", "PRY", "PER", "URY", "VEN",
  "BLZ", "SUR", "GUY"
)

# Pull one reporter at a time to stay within free-tier request limits
get_exports <- function(iso) {
  # The API allows at most 12 consecutive years per query
  windows <- list(c(2005, 2014), c(2015, 2025))
  map(windows, \(w) {
    Sys.sleep(1)
    tryCatch(
      ct_get_data(
        reporter = iso,
        partner = c("USA", "CHN"),
        commodity_code = "TOTAL",
        flow_direction = "export",
        start_date = w[1],
        end_date = w[2],
        frequency = "A"
      ),
      error = function(e) {
        message("Failed for ", iso, " ", w[1], "-", w[2], ": ", conditionMessage(e))
        NULL
      }
    )
  }) |> list_rbind()
}

# Download once, then reuse the saved copy. To force a fresh download later, uncomment lines 38–39 and run them once.
# raw <- map(latam, get_exports) |> list_rbind()
# saveRDS(raw, "import/comtrade_latam_exports.rds")
raw <- readRDS("import/comtrade_latam_exports.rds")

trade <- raw |>
  select(year = period, reporter = reporter_desc, partner = partner_desc, value = primary_value) |>
  mutate(year = as.integer(year))

# One plot per country
plots <- trade |>
  split(~reporter) |>
  map(\(d) {
    ggplot(d, aes(year, value / 1e9, color = partner)) +
      geom_line(linewidth = 1) +
      ggrepel::geom_text_repel(
        data = slice_max(d, year, by = partner),
        aes(label = partner), hjust = 0, direction = "y", nudge_x = 0.3,
        xlim = c(NA, Inf), segment.color = NA, fontface = "bold"
      ) +
      scale_x_continuous(breaks = c(2005, 2015, 2025),
                         expand = expansion(mult = c(0.02, 0.15))) +
      coord_cartesian(clip = "off") +
      guides(color = "none") +
      labs(title = paste("Exports from", str_remove(d$reporter[1], " \\(Plurinational State of\\)")), x = NULL,
           y = "Exports (USD billions)")
  })

plots

# ---- Top trading partners plot for any country ----
library(bbplot)

# Current EU27 members; the EU is summed from members for a consistent series
eu27 <- c(
  "AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN", "FRA", "DEU", "GRC", "HUN", "IRL",
  "ITA", "LVA", "LTU", "LUX", "MLT", "NLD", "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE"
)

# Fixed colour per partner so it is identical in every plot; China is the most salient.
# Partners not listed get a stable colour from a fallback pool (based on their name).
partner_colors <- c(
  "China" = "#E4002B",
  "USA" = "#1F5FA8",
  "EU27" = "#E0A100",
  "Brazil" = "#2E8B57",
  "Argentina" = "#7FB7E6",
  "Chile" = "#8E6BBF",
  "Mexico" = "#5B8C5A",
  "Colombia" = "#C9A66B",
  "Peru" = "#B07A9E",
  "Canada" = "#4A4A4A",
  "India" = "#E8873A",
  "Japan" = "#7A9CA8",
  "Rep. of Korea" = "#3FA7A0",
  "United Kingdom" = "#8C8C8C",
  "Switzerland" = "#A86B4F",
  "Paraguay" = "#9AC26B",
  "Uruguay" = "#6F8FD8",
  "Bolivia (Plurinational State of)" = "#B8B04A",
  "Ecuador" = "#D18AA5",
  "Guatemala" = "#5FA8A0",
  "Panama" = "#C97B63",
  "Honduras" = "#7C9A3D",
  "El Salvador" = "#9A8FC4",
  "Taiwan" = "#D4A5A5"
)
fallback_colors <- c("#6D6875", "#99A88C", "#B5838D", "#8DA9C4", "#A68A64", "#7D8F69", "#9C89B8", "#C3B59F")

colors_for <- function(partners) {
  partners <- as.character(partners)
  cols <- partner_colors[partners]
  missing <- is.na(cols)
  if (any(missing)) {
    idx <- vapply(partners[missing], \(p) sum(utf8ToInt(p)) %% length(fallback_colors) + 1, numeric(1))
    cols[missing] <- fallback_colors[idx]
  }
  set_names(cols, partners)
}

# Download exports + imports with all partners; cached in import/ unless refresh = TRUE
get_partner_trade <- function(iso, start_year, end_year, refresh = FALSE) {
  cache <- file.path("import", paste0("comtrade_", tolower(iso), "_partners.rds"))
  if (file.exists(cache) && !refresh) {
    cached <- readRDS(cache)
    # Compare with the requested range, since some countries lack data for some years
    req <- attr(cached, "requested")
    if (!is.null(req) && req[1] <= start_year && req[2] >= end_year) {
      return(cached)
    }
  }
  # The API allows at most 12 consecutive years per query
  starts <- seq(start_year, end_year, by = 12)
  raw <- map(starts, \(s) {
    ct_get_data(
      reporter = iso,
      partner = "all_countries",
      flow_direction = c("Export", "Import"),
      commodity_code = "TOTAL",
      start_date = s,
      end_date = min(s + 11, end_year),
      frequency = "A"
    )
  }) |> list_rbind()
  attr(raw, "requested") <- c(start_year, end_year)
  dir.create("import", showWarnings = FALSE)
  saveRDS(raw, cache)
  raw
}

# plot_top_partners(): line chart of a country's top trading partners over time.
#
# Arguments
#   iso         Reporter ISO3 code, e.g. "ARG", "CHL", "MEX"
#   start_year  First year (default 2000)
#   end_year    Last year (default 2025)
#   n           Number of partners shown (default 5)
#   refresh     TRUE forces a new download instead of using the cache in import/ (default FALSE)
#
# Partners are ranked by trade (exports + imports) in the latest year with data;
# EU27 members are summed into one bloc. Returns the ggplot and saves a PNG to export/.
#
# Notes on the data
# - "Other Asia, nes" is Comtrade's category for Asian trade that isn't attributed to a named
#   country. Reporters mostly use it for Taiwan, but it could also include other small Asian
#   partners. It is treated as Taiwan here, which is a standard approximation, not an exact match.
# - Cuba: data is missing for 2007-2015, which shows as a gap in the plot. The ranking uses
#   2022 as its latest year.
# - Venezuela: data stops at 2013, and its USA series swings sharply in 2007-2008, which
#   looks like a reporting problem.
# - Haiti: in Comtrade as a reporter only for 2013-2017, with no data before or after in this
#   pull. Its 2016 export spike looks like a one-off, and the series ends too early for the
#   2000-2025 window. Filling 2018 onward would need mirror data (e.g. USA/China exports to Haiti).
plot_top_partners <- function(iso, start_year = 2000, end_year = 2025, n = 5, refresh = FALSE) {
  iso <- toupper(iso)
  raw <- get_partner_trade(iso, start_year, end_year, refresh)
  country <- na.omit(raw$reporter_desc)[1] |> str_remove(" \\(Plurinational State of\\)")

  trade <- raw |>
    # Drop empty placeholder rows and non-country categories (Free Zones, regional "nes" groups)
    # Comtrade reports Taiwan under "Other Asia, nes"
    mutate(partner_desc = if_else(partner_desc == "Other Asia, nes", "Taiwan", partner_desc)) |>
    filter(
      !is.na(period),
      # Exclude the reporter itself (e.g. Panama's records of imports "from" Panama)
      partner_iso != reporter_iso,
      !partner_desc %in% c("World", "Free Zones"),
      !str_detect(partner_desc, ", nes$")
    ) |>
    mutate(
      year = as.integer(period),
      partner = if_else(partner_iso %in% eu27, "EU27", partner_desc)
    ) |>
    summarise(value = sum(primary_value, na.rm = TRUE), .by = c(year, partner))

  latest <- max(trade$year)
  top_partners <- trade |>
    filter(year == latest) |>
    slice_max(value, n = n) |>
    pull(partner)

  p <- trade |>
    filter(partner %in% top_partners) |>
    # Make missing years explicit so lines break instead of bridging gaps
    complete(year = full_seq(year, 1), partner) |>
    mutate(partner = factor(partner, levels = top_partners)) |>
    ggplot(aes(year, value / 1e9, color = partner)) +
    geom_line(linewidth = 1) +
    geom_hline(yintercept = 0, linewidth = 1, colour = "#333333") +
    # Direct labels at the last year with data for each partner
    ggrepel::geom_text_repel(
      data = \(d) d |> filter(!is.na(value)) |> slice_max(year, by = partner),
      aes(label = partner), hjust = 0, direction = "y", nudge_x = 0.3,
      xlim = c(NA, Inf), segment.color = NA, fontface = "bold", size = 4,
      box.padding = 0.5, force = 2, max.iter = 20000
    ) +
    scale_color_manual(values = colors_for(top_partners), guide = "none") +
    # Ticks every 5 years, counted back from the latest year so it is always labelled
    scale_x_continuous(
      breaks = \(lim) rev(seq(latest, ceiling(lim[1]), by = -5)),
      expand = expansion(mult = c(0.02, 0.15))
    ) +
    coord_cartesian(clip = "off") +
    labs(
      title = paste0(country, "'s top ", n, " trading partners"),
      subtitle = "Exports + imports",
      y = "USD billions",
      caption = "Source: UN Comtrade"
    ) +
    bbc_style() +
    # bbc_style() hides axis titles by default
    theme(
      axis.title.y = element_text(size = 14, colour = "#222222", hjust = 1),
      plot.caption = element_text(size = 10, colour = "#555555", hjust = 1)
    )

  dir.create("export", showWarnings = FALSE)
  ggsave(file.path("export", paste0(tolower(iso), "_top", n, "_partners.png")), p,
         width = 640 / 72, height = 450 / 72, dpi = 72)
  p
}

# Examples
# plot_top_partners("ARG")                                 # defaults: 2000-2025, top 5
# plot_top_partners("CHL", start_year = 2010)              # shorter period
# plot_top_partners("BRA", n = 8)                          # top 8 partners
# plot_top_partners("MEX", start_year = 2015, end_year = 2024, n = 6)
# plot_top_partners("COL", refresh = TRUE)                 # re-download instead of using the cache

# ---- Main goods/services traded with one partner ----
# Downloads (and caches) all commodity lines for one reporter-partner-year.
# Partner can be an ISO3 code or "EU27" (members are summed into one bloc).
get_commodity_trade <- function(iso, partner, year, flow = "Export",
                                type = c("goods", "services"), refresh = FALSE) {
  iso <- toupper(iso)
  type <- match.arg(type)
  flow <- match.arg(flow, c("Export", "Import"))
  partner <- toupper(partner)
  cache <- file.path(
    "import",
    paste0("comtrade_", tolower(iso), "_", tolower(partner), "_", tolower(type),
           "_", tolower(flow), "_", year, ".rds")
  )
  if (file.exists(cache) && !refresh) {
    return(readRDS(cache))
  }
  partners <- if (partner == "EU27") eu27 else partner
  raw <- ct_get_data(
    type = type,
    commodity_classification = if (type == "goods") "HS" else "EB10",
    commodity_code = "everything",
    flow_direction = flow,
    reporter = iso,
    partner = partners,
    start_date = year,
    end_date = year,
    frequency = "A"
  )
  dir.create("import", showWarnings = FALSE)
  saveRDS(raw, cache)
  raw
}

# Commodity descriptions are very long; keep the first clause and trim
shorten_label <- function(x, width = 44) {
  x |>
    str_remove("^[0-9.]+\\s+") |>
    str_remove(";.*$") |>
    str_trim() |>
    str_trunc(width)
}

# plot_top_commodities(): horizontal bar chart of the main goods (or services)
# one country trades with a single partner in a given year.
#
# Arguments
#   iso      Reporter ISO3 code, e.g. "ARG", "CHL", "MEX"
#   partner  Partner ISO3 code or "EU27", e.g. "CHN", "USA"
#   year     Year to report (default 2025)
#   n        Number of items shown (default 10)
#   flow     "Export" (default) or "Import"
#   type     "goods" (default, HS 2-digit chapters) or "services" (EBOPS top categories)
#   refresh  TRUE forces a new download instead of using the cache in import/
#
# Bars are sorted biggest to smallest. Share labels are the item's share of the
# country's total trade in that category with the partner.
plot_top_commodities <- function(iso, partner, year = 2025, n = 10,
                                 flow = "Export", type = c("goods", "services"),
                                 refresh = FALSE) {
  iso <- toupper(iso)
  partner <- toupper(partner)
  type <- match.arg(type)
  flow <- match.arg(flow, c("Export", "Import"))

  raw <- get_commodity_trade(iso, partner, year, flow, type, refresh)
  if (!"primary_value" %in% names(raw) || nrow(raw) == 0) {
    hint <- if (type == "services") {
      paste0("\nBilateral services data is very sparse in UN Comtrade (most reporters ",
             "only publish services totals against World). Try type = \"goods\".")
    } else ""
    stop("No ", type, " data for ", iso, " -> ", partner, " in ", year, ".", hint)
  }

  country <- na.omit(raw$reporter_desc)[1] |>
    str_remove(" \\(Plurinational State of\\)")
  partner_name <- if (partner == "EU27") "the EU" else na.omit(raw$partner_desc)[1]

  # Goods: HS 2-digit chapters. Services: top-level EBOPS categories.
  # Total rows are dropped so shares are computed against the sum of categories.
  level <- if (type == "goods") 2 else 1
  items <- raw |>
    filter(!is.na(primary_value), aggr_level == level) |>
    summarise(value = sum(primary_value, na.rm = TRUE), .by = c(cmd_code, cmd_desc)) |>
    filter(value > 0)

  items <- items |>
    mutate(share = value / sum(value), label = shorten_label(cmd_desc))

  # Truncation can make two chapters share a label (e.g. HS 61 and 62), which would
  # collapse them into one stacked bar. Disambiguate duplicates with the code.
  dup <- duplicated(items$label) | duplicated(items$label, fromLast = TRUE)
  items$label[dup] <- paste0(items$label[dup], " (", items$cmd_code[dup], ")")

  # Ascending order so the biggest bar sits at the top after coord_flip()
  items <- mutate(items, label = fct_reorder(label, value))

  top <- slice_max(items, value, n = n)

  # Use millions for small bilateral flows (< 10 billion) so the axis stays readable
  unit <- if (max(top$value) < 1e10) {
    list(divisor = 1e6, label = "USD millions")
  } else {
    list(divisor = 1e9, label = "USD billions")
  }

  p <- ggplot(top, aes(label, value / unit$divisor)) +
    geom_col(fill = "#1F5FA8", width = 0.7) +
    # Share labels just past the end of each bar (readable for short bars too)
    geom_text(aes(label = scales::percent(share, accuracy = 1)), hjust = -0.1,
              colour = "#222222", size = 3.5, fontface = "bold") +
    coord_flip() +
    scale_y_continuous(
      breaks = scales::breaks_pretty(n = 4),
      labels = scales::label_number(big.mark = ","),
      expand = expansion(mult = c(0, 0.12))
    ) +
    labs(
      title = paste0(country, "'s main ", type, " ", tolower(flow), "s"),
      subtitle = paste0(if (flow == "Export") "to " else "from ", partner_name, ", ", year),
      x = NULL,
      y = unit$label,
      caption = "Source: UN Comtrade"
    ) +
    bbc_style() +
    theme(
      # Align title/caption to the whole plot so long y labels don't push them off
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(size = 20),
      plot.subtitle = element_text(size = 14, margin = margin(4, 0, 8, 0)),
      axis.title.x = element_text(size = 14, colour = "#222222"),
      axis.text.x = element_text(size = 12),
      axis.text.y = element_text(size = 9),
      # Drop the per-row gridlines
      panel.grid.major.y = element_blank(),
      plot.caption = element_text(size = 10, colour = "#555555", hjust = 1)
    )

  p
}

# Examples
# plot_top_commodities("ARG", "CHN")                       # Argentina's exports to China, 2025
# plot_top_commodities("BRA", "USA", year = 2022)          # another year
# plot_top_commodities("CHL", "EU27", flow = "Import")     # imports from the EU
# plot_top_commodities("MEX", "USA", flow = "Import", n = 5)  # imports, top 5
# type = "services" is supported but bilateral services data is sparse in Comtrade

# Generate the chart and save it to export/ (640x450 px, matching the other charts)
p_commodities <- plot_top_commodities("NIC", "USA", year = 2025, n=10)
p_commodities
dir.create("export", showWarnings = FALSE)
ggsave(file.path("export", "nic_top10_goods_to_usa_2025.png"), p_commodities,
       width = 640 / 72, height = 450 / 72, dpi = 72)


# ---- Heatmap: trade share by country and partner ----
# plot_partner_heatmap(): rows are Latin American countries (A-Z from top to bottom), columns
# are trading partners. Cells show each partner's share of the country's total trade
# (exports + imports) in `year`. Partners shown = union of each country's top `n` partners.
# Grey cells = no data for that country in `year` (e.g. Cuba, Venezuela, Honduras for 2025).
# Uses the cached files in import/ (run plot_top_partners() or get_partner_trade() first).
# Writes a PNG and an interactive HTML (hovering a value enlarges it and shows a tooltip).
plot_partner_heatmap <- function(year = 2025, n = 5, countries = latam) {
  raw <- map(countries, \(iso) {
    get_partner_trade(iso, 2000, 2025)
  }) |> list_rbind() |>
    # Exclude the reporter itself from partners and from the denominator
    filter(!is.na(period), partner_iso != reporter_iso) |>
    mutate(
      country = str_remove(reporter_desc, " \\(Plurinational State of\\)"),
      yr = as.integer(period)
    )

  # Denominator: total trade with all partners, including unattributed "nes" areas
  totals <- raw |>
    summarise(total = sum(primary_value, na.rm = TRUE), .by = c(country, yr))

  # Same partner cleaning as plot_top_partners()
  trade <- raw |>
    mutate(partner_desc = if_else(partner_desc == "Other Asia, nes", "Taiwan", partner_desc)) |>
    filter(!partner_desc %in% c("World", "Free Zones"), !str_detect(partner_desc, ", nes$")) |>
    mutate(partner = if_else(partner_iso %in% eu27, "EU27", partner_desc)) |>
    summarise(value = sum(primary_value, na.rm = TRUE), .by = c(country, yr, partner)) |>
    left_join(totals, by = c("country", "yr")) |>
    mutate(share = value / total)

  in_year <- filter(trade, yr == year)
  partners <- in_year |>
    slice_max(value, n = n, by = country) |>
    distinct(partner) |>
    pull(partner)
  partner_order <- in_year |>
    filter(partner %in% partners) |>
    summarise(mean_share = mean(share), .by = partner) |>
    arrange(desc(mean_share)) |>
    pull(partner)

  all_countries <- sort(unique(raw$country))
  has_data <- unique(in_year$country)

  plot_data <- expand_grid(country = all_countries, partner = partner_order) |>
    left_join(select(in_year, country, partner, share), by = c("country", "partner")) |>
    # Countries with data but no recorded trade with a partner get 0; others stay NA (grey)
    mutate(
      share = if_else(is.na(share) & country %in% has_data, 0, share),
      country = factor(country, levels = rev(all_countries)),
      partner = factor(partner, levels = partner_order),
      # Hidden values get a no-break space: an empty string makes ggiraph drop the element
      label = if_else(!is.na(share) & share >= 0.01,
                      scales::percent(share, accuracy = 1), "\u00a0")
    )

  p <- ggplot(plot_data, aes(partner, country, fill = share)) +
    geom_tile(colour = "white", linewidth = 0.5) +
    # Hovering the value label enlarges it (no tooltip box)
    geom_text_interactive(
      aes(
        label = label,
        data_id = paste("label", country, partner),
        # White text on dark tiles, dark text on light tiles
        colour = !is.na(share) & share >= 0.35
      ),
      size = 3,
      hover_css = "font-size: 18px; font-weight: bold; cursor: default;"
    ) +
    scale_colour_manual(values = c("FALSE" = "#222222", "TRUE" = "white"), guide = "none") +
    scale_x_discrete(position = "top") +
    scale_fill_gradient(
      low = "#F4F6F8", high = "#1F5FA8", na.value = "#D9D9D9",
      labels = scales::percent, limits = c(0, NA)
    ) +
    labs(
      title = "Who Latin America trades with",
      subtitle = paste0("Share of each country's total trade (exports + imports), ", year),
      caption = "Source: UN Comtrade"
    ) +
    bbc_style() +
    theme(
      legend.position = "right",
      legend.text = element_text(size = 10),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 0),
      axis.text.y = element_text(size = 10),
      panel.grid.major = element_blank(),
      plot.caption = element_text(size = 9, colour = "#555555", hjust = 1)
    )

  dir.create("export", showWarnings = FALSE)
  ggsave(file.path("export", paste0("latam_partner_heatmap_", year, ".png")), p,
         width = 900 / 72, height = 640 / 72, dpi = 72)

  # Interactive version: hovering a value doubles its size (no tooltip box).
  # Saved self-contained so it can be embedded in a Quarto doc.
  girafe(
    ggobj = p,
    width_svg = 12, height_svg = 8.5,
    options = list(
      opts_hover(css = "cursor: default;"),
      opts_sizing(rescale = TRUE)
    )
  ) |>
    save_widget_slim(
      file.path("export", paste0("latam_partner_heatmap_", year, ".html"))
    )
  p
}

# Generate and save the heatmap (export/latam_partner_heatmap_2025.png + .html)
plot_partner_heatmap()

# plot_partner_heatmap()                       # 2025, partners in any country's top 5
# plot_partner_heatmap(year = 2022, n = 3)     # another year, fewer partners

# ---- Mercosur vs China, EU and USA, 2025 ----
# Grouped bar chart: one bar per power for each Mercosur country. Goods only
# (Comtrade "TOTAL" = exports + imports of goods). Countries ordered by total trade.
mercosur <- c("ARG", "BOL", "BRA", "PRY", "URY")
partners_3 <- c(Chine = "China", UE = "EU27", "É.-U." = "USA")

mercosur_trade <- map(mercosur, \(iso) {
  readRDS(file.path("import", paste0("comtrade_", tolower(iso), "_partners.rds"))) |>
    filter(as.integer(period) == 2025, !is.na(primary_value)) |>
    mutate(partner = if_else(partner_iso %in% eu27, "EU27", partner_desc)) |>
    summarise(value = sum(primary_value, na.rm = TRUE), .by = partner) |>
    mutate(iso = iso)
}) |> list_rbind()

country_names <- c(
  ARG = "Argentine", BOL = "Bolivie", BRA = "Brésil", PRY = "Paraguay", URY = "Uruguay"
)

# Country order: biggest total trade at the top
country_order <- mercosur_trade |>
  summarise(total = sum(value), .by = iso) |>
  arrange(desc(total)) |>
  pull(iso)
top_country <- country_order[1]

bar_data <- mercosur_trade |>
  filter(partner %in% unname(partners_3)) |>
  mutate(
    country = factor(country_names[iso], levels = rev(country_names[country_order])),
    # Fixed order inside each country group: Chine, UE, É.-U.
    partner = factor(names(partners_3)[match(partner, partners_3)], levels = names(partners_3))
  )

bar_colors <- c(Chine = "#E4002B", UE = "#E0A100", "É.-U." = "#1F5FA8")
dodge <- 0.6

# Values under 10 get one decimal so the small countries stay readable
fmt_value <- function(x) {
  if_else(x < 10,
          scales::number(x, accuracy = 0.1, decimal.mark = ",", big.mark = " "),
          scales::number(x, accuracy = 1, big.mark = " "))
}

# Partner names go where the top country's value labels would be
top_country_name <- country_names[top_country]

p_mercosur <- ggplot(bar_data, aes(y = country, x = value / 1e9, fill = partner)) +
  geom_col(position = position_dodge(width = dodge, reverse = TRUE), width = dodge) +
  # Value at the end of every bar except the top country, which gets named instead
  geom_text(
    aes(label = if_else(country == top_country_name, "", fmt_value(value / 1e9))),
    position = position_dodge(width = dodge, reverse = TRUE), hjust = -0.35,
    size = 3.5, colour = "#444444", show.legend = FALSE
  ) +
  # Direct labels just after the top country's bars
  geom_text(
    data = \(d) filter(d, country == top_country_name),
    aes(label = partner, colour = partner),
    position = position_dodge(width = dodge, reverse = TRUE), hjust = -0.15,
    size = 4.2, fontface = "bold", show.legend = FALSE
  ) +
  scale_fill_manual(values = bar_colors, guide = "none") +
  scale_colour_manual(values = bar_colors, guide = "none") +
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 6),
    labels = scales::label_number(big.mark = " "),
    expand = expansion(mult = c(0, 0.18))
  ) +
  coord_cartesian(clip = "off") +
  labs(y ldentr
    title = "L'UE face à la Chine et aux États-Unis en Amérique du Sud",
    subtitle = "Pays du Mercosur, 2025. Exportations et importations (hors services)",
    x = "Milliards de dollars US",
    y = NULL,
    caption = "Source: UN Comtrade"
  ) +
  bbc_style() +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title = element_text(size = 17),
    plot.subtitle = element_text(size = 13, margin = margin(4, 0, 10, 0)),
    axis.title.x = element_text(size = 10, colour = "#222222"),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 13),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(colour = "#DDDDDD", linewidth = 0.4),
    plot.caption = element_text(size = 10, colour = "#555555", hjust = 1)
  )

p_mercosur

dir.create("export", showWarnings = FALSE)
ggsave(file.path("export", "mercosur_china_eu_usa_2025.png"), p_mercosur,
       width = 640 / 72, height = 480 / 72, dpi = 72)


# ---- Sankey: what a country trades with one partner ----
# plot_trade_sankey(): flow chart of a bilateral relationship in one year:
#   Left bar   total trade, one thin vertical strip, exports above imports
#   Flows      pale ribbons run from each direction's block to its HS chapters
#   Right bar  the chapters, one thin segment each, ordered by size
# Each chapter gets its own colour, used for its ribbon, its segment and its label, so a
# flow can be traced end to end; exports are blue, imports salmon, "Other" (the pooled
# smaller chapters) grey. Chapter labels sit in one column right of the chapter bar, spread
# down it so they never collide, each tied to its segment by a short comb tick. Values and
# shares are printed beside every chapter, not just the largest.
#
# Arguments
#   iso      Reporter ISO3 code, e.g. "PER"
#   partner  Partner ISO3 code or "EU27", e.g. "CHN", "USA"
#   year     Year to report (default 2025)
#   n        Main categories kept per flow; the rest are pooled into "Other" (default 12).
#            Use c(exports, imports) when one side is far smaller than the other and would
#            otherwise carry more labels than its band can hold.
#   type     "goods" (default, HS 2-digit chapters) or "services" (EBOPS top level)
#   refresh  TRUE forces a new download instead of using the cache in import/
#   title    Optional title override; the default is "<country>'s trade with <partner>, $bn, <year>"
#   detail_n Number of HS4 lines printed inside each large chapter band (0 = off, default)
#   detail_min Smallest chapter, as a share of total trade, that may carry that list
#
# Values come from get_commodity_trade(), so the usual cache in import/ applies.
# The labels in column 3 are placed one-dimensionally: each starts at its box's height and is
# pushed down only as far as needed, so full category names never collide.
plot_trade_sankey <- function(iso, partner, year = 2025, n = 12,
                              type = c("goods", "services"), refresh = FALSE,
                              title = NULL, detail_n = 0, detail_min = 0.06) {
  iso <- toupper(iso); partner <- toupper(partner); type <- match.arg(type)
  level <- if (type == "goods") 2 else 1
  # HS4 lines, collected alongside the chapters and used for the in-band detail text
  subs <- tibble()

  get_items <- function(flow, n_flow) {
    raw <- get_commodity_trade(iso, partner, year, flow, type, refresh)
    if (!"primary_value" %in% names(raw) || nrow(raw) == 0) {
      stop("No ", type, " data for ", iso, " -> ", partner, " in ", year, " (", flow, ").")
    }
    items <- raw |>
      filter(!is.na(primary_value), aggr_level == level) |>
      summarise(value = sum(primary_value, na.rm = TRUE), .by = c(cmd_code, cmd_desc)) |>
      filter(value > 0) |>
      arrange(desc(value))
    if (type == "goods") {
      subs <<- bind_rows(subs, raw |>
        filter(!is.na(primary_value), aggr_level == level + 2) |>
        summarise(value = sum(primary_value, na.rm = TRUE), .by = c(cmd_code, cmd_desc)) |>
        filter(value > 0) |>
        mutate(dir = if (flow == "Export") "ex" else "im"))
    }
    if (nrow(items) > n_flow) {
      items <- bind_rows(
        items[seq_len(n_flow), ],
        tibble(cmd_code = "OTHER", cmd_desc = "Other", value = sum(items$value[-seq_len(n_flow)]))
      )
    }
    items |> mutate(label = str_wrap(cmd_desc, 95), share = value / sum(value))
  }

  ex <- get_items("Export", n[1]); im <- get_items("Import", n[min(2, length(n))])

  info <- get_commodity_trade(iso, partner, year, "Export", type)
  country <- na.omit(info$reporter_desc)[1] |> str_remove(" \\(Plurinational State of\\)")
  partner_name <- if (partner == "EU27") "the EU" else na.omit(info$partner_desc)[1]

  E <- sum(ex$value); I <- sum(im$value); H <- E + I
  ex_share <- E / H
  bh <- 0.006                     # half-width of the two vertical bars

  # Billions, or millions for flows under $0.1bn so small chapters don't read "$0.0bn"
  bn <- function(v) if_else(
    v < 1e8,
    paste0("$", scales::number(v / 1e6, big.mark = ","), "m"),
    paste0("$", scales::number(v / 1e9, accuracy = 0.1, big.mark = ","), "bn")
  )
  short <- function(x) if_else(nchar(x) > 60, paste0(str_sub(x, 1, 59), "\u2026"), x)

  # One colour per HS chapter: blue for exports, salmon for imports, grey for the pooled "Other"
  grey <- "#9AA5AE"
  ch_cols <- function(items, ramp) {
    k <- nrow(items) - as.integer(items$cmd_code[nrow(items)] == "OTHER")
    c(colorRampPalette(ramp)(k), rep(grey, nrow(items) - k))
  }

  # Chapters ordered by size along the bottom bar, the pooled "Other" boxes last
  ch <- bind_rows(
    ex |> mutate(dir = "ex", col = ch_cols(ex, c("#125A9E", "#5FA3DC")),
                 tcol = ch_cols(ex, c("#0B3E73", "#1F6CB0"))),
    im |> mutate(dir = "im", col = ch_cols(im, c("#A6391C", "#D0803F")),
                 tcol = ch_cols(im, c("#7C2A16", "#A8501F")))
  ) |>
    # exports first, then imports; within each block by size, pooled "Other" last
    arrange(dir, cmd_code == "OTHER", desc(value)) |>
    mutate(key = paste0(dir, row_number()),
           y0 = lag(cumsum(value / H), default = 0),
           y1 = cumsum(value / H),
           mid = (y0 + y1) / 2,
           name = if_else(cmd_code == "OTHER",
                          paste0("Other (", if_else(dir == "ex", "exports", "imports"), ")"),
                          short(str_remove(cmd_desc, ";.*$"))),
           val = paste0(bn(value), " \u00b7 ",
                        if_else(share < 0.01, percent(share, accuracy = 0.1),
                                percent(share, accuracy = 1))))

  # Two chapters can shorten to the same label (e.g. HS 61 and 62); add the code
  dup <- duplicated(ch$name) | duplicated(ch$name, fromLast = TRUE)
  ch$name[dup] <- paste0(ch$name[dup], " (", ch$cmd_code[dup], ")")

  # Left bar: total trade, exports above imports
  left_bar <- tibble(ymin = c(0, ex_share), ymax = c(ex_share, 1), fill = c("top_ex", "top_im"))

  # Each chapter leaves its direction's block of the left bar, in chapter-bar order
  seg <- ch |>
    group_by(dir) |>
    mutate(w = y1 - y0,
           s0 = if_else(dir == "ex", 0, ex_share) + lag(cumsum(w), default = 0),
           s1 = if_else(dir == "ex", 0, ex_share) + cumsum(w)) |>
    ungroup() |>
    select(key, s0, s1, t0 = y0, t1 = y1)

  # Ribbons run from the left bar to the chapter bar
  ribbon <- function(s0, s1, t0, t1, id, npts = 90) {
    u <- seq(0, 1, length.out = npts)
    e <- u^2 * (3 - 2 * u)
    tibble(x = bh + u * (1 - 2 * bh), ymin = s0 + (t0 - s0) * e,
           ymax = s1 + (t1 - s1) * e, id = id)
  }
  flows <- pmap(seg, \(key, s0, s1, t0, t1) ribbon(s0, s1, t0, t1, key)) |>
    list_rbind() |>
    reframe(x = c(x, rev(x)), y = c(ymin, rev(ymax)), .by = id)

  flow_cols <- c(set_names(ch$col, ch$key), top_ex = "#1F5FA8", top_im = "#C8860D")
  text_cols <- c(set_names(ch$tcol, ch$key), top_ex = "#1F5FA8", top_im = "#9A6200")

  # Labels: one column right of the chapter bar, spread down it so they never collide
  # Two passes so no label is left stranded: push down from the top, then, if the stack
  # runs past the bottom of the column, pull back up from there keeping the same spacing.
  spread_col <- function(y, gap = 0.047, lo = 0.02, hi = 0.98) {
    y <- sort(y)
    n <- length(y)
    for (i in seq_len(n)[-1]) y[i] <- max(y[i], y[i - 1] + gap)
    if (y[n] > hi) {
      y[n] <- hi
      for (i in rev(seq_len(n - 1))) y[i] <- min(y[i], y[i + 1] - gap)
    }
    # Too many labels to fit at this spacing: spread them evenly over the column
    if (y[1] < lo) y <- seq(lo, hi, length.out = n)
    y
  }
  # A main chapter (>= 6% of its flow) carries its name and value inside its own band, with the
  # text scaled to the band. Thinner chapters are listed to the right, spread down their own
  # block, and each is tied back to its band by a short connector.
  x_in <- 0.40
  x_anchor <- 0.48
  x_out <- 0.56
  # One data unit is ~1200 SVG points (23.6in wide widget, 15pt margins, x range of 1.39)
  pt_per_unit <- (1700 - 30) / 1.39
  # Widest a label may be (in points) and still sit between the left bar and the chapter column.
  # A character is ~0.56 em wide, i.e. ~1.59 pt per mm of font size.
  fit_pt <- 2 * min(x_in - 0.03, 0.98 - x_in) * pt_per_unit
  u <- (x_anchor - bh) / (1 - 2 * bh)
  e <- u^2 * (3 - 2 * u)
  lab <- ch |>
    left_join(seg, by = "key") |>
    mutate(yc = (s0 + s1) / 2 + (mid - (s0 + s1) / 2) * e,
           txt = paste0(name, "  \u00b7  ", val),
           # the label column is narrower than the bands, so its names are cut shorter
           txt_o = paste0(shorten_label(name, 40), "  \u00b7  ", val),
           # A label sits inside its band only if the band is tall enough to hold it: the chapter
           # needs weight both in its own flow (share) and in total trade (value / H). A side
           # worth less than 15% of the trade is too short for inside labels -- they would run
           # into the column on the right -- so every chapter on such a side is listed there,
           # e.g. Costa Rica's exports to China, which are 9% of that relationship.
           inside = share >= 0.06 & value / H >= 0.025 &
             if_else(dir == "ex", ex_share, 1 - ex_share) >= 0.15,
           # sized to its band, but never wider than the space it has
           sz = if_else(inside,
                        pmin(10.5, 4.2 + 16 * share, fit_pt / (1.59 * nchar(txt))),
                        5.0)) |>
    arrange(yc)

  # Top HS4 lines of each chapter, one per row, biggest first. The code is kept so a truncated
  # name can still be looked up, and lines below 5% of the chapter are dropped.
  sub_txt <- tibble(dir = character(), chapter = character(), txt_sub = character())
  if (nrow(subs) > 0) {
    sub_txt <- subs |>
      mutate(chapter = substr(cmd_code, 1, 2)) |>
      mutate(ch_total = sum(value), .by = c(dir, chapter)) |>
      slice_max(value, n = detail_n, by = c(dir, chapter), with_ties = FALSE) |>
      filter(value / ch_total >= 0.05) |>
      arrange(desc(value)) |>
      summarise(txt_sub = paste0(cmd_code, "  ", shorten_label(cmd_desc, 36), "  ",
                                 percent(value / ch_total, accuracy = 1), collapse = "\n"),
                .by = c(dir, chapter))
  }

  # Chapters that carry an HS4 list get their name wrapped over two lines, so name, value and list
  # can all be set larger inside a tall band. Everything is sized to stay within the band; a list
  # that cannot be set legibly is dropped and the chapter keeps its single-line label.
  # mm_y: data units per mm of text (1050px tall panel, y range 1.06)
  mm_y <- 0.0033
  widest_of <- \(s) map_int(str_split(s, "\n"), \(x) max(nchar(x)))
  lab <- lab |>
    mutate(chapter = substr(cmd_code, 1, 2)) |>
    left_join(sub_txt, by = c("dir", "chapter")) |>
    mutate(frac = value / H,
           nsub = if_else(is.na(txt_sub), 0L, str_count(txt_sub, "\n") + 1L),
           # mm of text the band can hold, then a budget split between the label and the list
           avail = 0.75 * frac / mm_y,
           nm2 = if_else(nsub > 0, str_wrap(str_remove(cmd_desc, ";.*$"), 44), NA_character_),
           txt2 = if_else(nsub > 0, paste0(nm2, "\n", val), txt),
           nmain = if_else(nsub > 0, str_count(txt2, "\n") + 1L, 1L),
           sz2 = pmin(10.5, 4.2 + 16 * share, fit_pt / (1.59 * widest_of(txt2)),
                      0.60 * avail / nmain),
           sz_sub2 = pmin(0.58 * sz2,
                          fit_pt / (1.59 * widest_of(replace_na(txt_sub, "x"))),
                          0.40 * avail / pmax(nsub, 1L)),
           detail = inside & nsub > 0 & frac >= detail_min & sz2 >= 4.5 & sz_sub2 >= 3)

  lab <- lab |>
    mutate(sz_main = if_else(detail, sz2, sz),
           txt_main = if_else(detail, txt2, txt),
           sz_sub = if_else(detail, sz_sub2, NA_real_),
           txt_sub = if_else(detail, txt_sub, NA_character_),
           main_h = if_else(detail, nmain * sz_main, sz_main),
           sub_h = if_else(detail, nsub * replace_na(sz_sub, 0), 0),
           # chapter label above the band centre, HS4 list centred below it, a small gap between
           gap = if_else(detail, 0.25 * sz_main, 0),
           y_main = yc - (sub_h + gap) * mm_y / 2,
           y_sub = yc + (main_h + gap) * mm_y / 2)

  # Hovering a label scales it to the largest label in the chart (size in ggplot mm -> CSS px)
  sz_max <- max(lab$sz_main, na.rm = TRUE)
  hover_css <- sprintf("font-size: %spx; font-weight: bold; cursor: default;",
                       round(sz_max * 72.27 / 25.4))
  # A hovered label is much wider than its resting text, so it is nudged left just far enough to
  # stay between the exports/imports column and the right edge of the panel. Widths are estimated
  # from the character count (~0.72 em per character, generous for bold sans-serif).
  x_left <- 0.03
  x_right <- 1.10
  char_pt <- 0.72 * sz_max * 72.27 / 25.4 * 0.75

  out <- lab |>
    filter(!inside) |>
    # spread within each direction's block so no label drifts past the exports/imports divide
    mutate(lo = if_else(dir == "ex", 0.015, ex_share + 0.012),
           hi = if_else(dir == "ex", ex_share - 0.012, 0.985)) |>
    group_by(dir) |>
    # A short block packs its labels tighter; the type shrinks with the spacing so a side worth
    # only a few hundred million dollars does not print its labels on top of one another.
    mutate(gap = min(0.024, (first(hi) - first(lo)) / max(n() - 1, 1)),
           ly = spread_col(yc, gap = gap, lo = first(lo), hi = first(hi)),
           sz = pmin(sz, 0.85 * gap / mm_y),
           # A block too short to hold inside labels starts its labels further left, so the
           # longest of them has room and does not crowd the chapter bar on the right.
           x_out_i = if_else(if_else(first(dir) == "ex", ex_share, 1 - ex_share) < 0.15,
                             0.50, x_out)) |>
    ungroup() |>
    mutate(txt = txt_o,
           lid = row_number(),
           # shift (in SVG points) that keeps the enlarged label inside the panel
           dx = round((pmax(x_left,
                            pmin(x_out_i, x_right - nchar(txt) * char_pt / pt_per_unit)) -
                         x_out_i) * pt_per_unit))

  # ggiraph takes one hover style per layer, so labels sharing a shift go in the same layer
  out_layers <- out |>
    group_by(dx) |>
    group_split() |>
    map(\(d) geom_text_interactive(
      data = d,
      aes(x = x_out_i, y = ly, label = txt, colour = key, size = sz, data_id = paste0(key, "_out")),
      hjust = 0, vjust = 0.5, fontface = "bold",
      hover_css = if (d$dx[1] == 0) hover_css else
        paste0(hover_css, " transform: translateX(", d$dx[1], "px);")
    ))

  links <- out |>
    pmap(\(lid, yc, ly, x_out_i, ...) tibble(lid = lid, x = c(x_anchor, x_out_i), y = c(yc, ly))) |>
    list_rbind()

  side_lab <- tibble(x = -0.035, y = c(ex_share / 2, ex_share + (1 - ex_share) / 2),
                     label = paste0(c("Exports ", "Imports "), bn(c(E, I)), "\n",
                                    percent(c(E, I) / H, accuracy = 1), " of trade"),
                     colour = c("top_ex", "top_im"))

  ggplot() +
    # Pale fills: the crossing ribbons carry no weight of their own
    geom_polygon(data = flows, aes(x = x, y = y, group = id, fill = id), alpha = 0.30) +
    geom_rect(data = left_bar, aes(xmin = -bh, xmax = bh, ymin = ymin, ymax = ymax, fill = fill),
              colour = "white", linewidth = 0.4) +
    geom_rect(data = ch, aes(xmin = 1 - bh, xmax = 1 + bh, ymin = y0, ymax = y1, fill = key),
              colour = "white", linewidth = 0.4) +
    geom_text(data = side_lab, aes(x = x, y = y, label = label, colour = colour),
              hjust = 1, vjust = 0.5, size = 7.5, fontface = "bold", lineheight = 0.95) +
    # Thin chapters: listed right of the ribbons, each tied back to its band
    geom_path(data = links, aes(x = x, y = y, group = lid), colour = "#9AA2AA",
              linewidth = 0.25) +
    # Main chapters: name and value inside their own band, text scaled to the band
    geom_text_interactive(data = filter(lab, inside),
              aes(y = y_main, label = txt_main, colour = key, size = sz_main,
                  data_id = paste0(key, "_in")),
              x = x_in, hjust = 0.5, vjust = 0.5, fontface = "bold", lineheight = 0.92,
              hover_css = hover_css) +
    # Main chapters: their largest HS4 lines, one size down, inside the same band
    geom_text(data = filter(lab, !is.na(txt_sub)),
              aes(y = y_sub, label = txt_sub, colour = key, size = sz_sub),
              x = x_in, hjust = 0.5, vjust = 0.5, fontface = "plain", lineheight = 0.95) +
    # Thin chapters: one layer per hover shift, so each label can move left as far as it needs
    out_layers +
    scale_fill_manual(values = flow_cols, guide = "none") +
    scale_colour_manual(values = text_cols, guide = "none") +
    scale_size_identity() +
    scale_x_continuous(limits = c(-0.19, 1.20), expand = expansion(mult = 0)) +
    scale_y_reverse(limits = c(1.03, -0.03), expand = expansion(mult = 0)) +
    coord_cartesian(clip = "off") +
    labs(title = if (is.null(title)) paste0(country, "'s trade with ", partner_name, ", $bn, ", year) else title,
         subtitle = paste0(if (type == "goods") "Goods only" else "Services only",
                           ". Total trade ",
                           bn((round(E / 1e9, 1) + round(I / 1e9, 1)) * 1e9), ". ", year),
         caption = "Source: UN Comtrade") +
    bbc_style() +
    theme(
      panel.grid.major.x = element_blank(), panel.grid.major.y = element_blank(),
      panel.grid.minor.x = element_blank(), panel.grid.minor.y = element_blank(),
      axis.text.x = element_blank(), axis.text.y = element_blank(),
      axis.title.x = element_blank(), axis.title.y = element_blank(),
      plot.title = element_text(size = 38, colour = "#121212", face = "bold"),
      # Same size as the Exports/Imports blocks beside the left bar (7.5mm ~ 21pt)
      plot.subtitle = element_text(size = 21, colour = "#5A5A5A"),
      plot.caption = element_text(size = 14, colour = "#6E6E6E", hjust = 1),
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.margin = margin(15, 15, 12, 15)
    )
}

# Examples
p_per_chn <- plot_trade_sankey("PER", "CHN", year = 2025, n = 12,
                               title = "Raw copper ore exports dominate Peru\u2013China trade")
dir.create("export", showWarnings = FALSE)
ggsave(file.path("export", "per_chn_trade_sankey_2025.png"), p_per_chn,
       width = 1700 / 72, height = 1050 / 72, dpi = 72, bg = "white")

# Interactive version: hovering a label scales it to the largest label size.
# Toolbar (top left) has zoom, fullscreen and PNG download.
girafe(
  ggobj = p_per_chn,
  width_svg = 1700 / 72, height_svg = 1050 / 72,
  options = list(
    opts_hover(css = "cursor: default;"),
    opts_toolbar(saveaspng = TRUE, pngname = "per_chn_trade_sankey_2025"),
    opts_sizing(rescale = TRUE)
  )
) |>
  save_widget_slim(
    file.path("export", "per_chn_trade_sankey_2025.html")
  )

p_chl_chn <- plot_trade_sankey("CHL", "CHN", year = 2025, n = 12,
                               title = "Raw copper ore exports dominate Chile\u2013China trade")
ggsave(file.path("export", "chl_chn_trade_sankey_2025.png"), p_chl_chn,
       width = 1700 / 72, height = 1050 / 72, dpi = 72, bg = "white")

p_per_usa <- plot_trade_sankey("PER", "USA", year = 2025, n = 12,
                               title = "Crude oil and fruit dominate Peru\u2013USA trade")
ggsave(file.path("export", "per_usa_trade_sankey_2025.png"), p_per_usa,
       width = 1700 / 72, height = 1050 / 72, dpi = 72, bg = "white")
girafe(
  ggobj = p_per_usa,
  width_svg = 1700 / 72, height_svg = 1050 / 72,
  options = list(
    opts_hover(css = "cursor: default;"),
    opts_toolbar(saveaspng = TRUE, pngname = "per_usa_trade_sankey_2025"),
    opts_sizing(rescale = TRUE)
  )
) |>
  save_widget_slim(
    file.path("export", "per_usa_trade_sankey_2025.html")
  )

# ---- Costa Rica's trade with the USA, the EU and China ----
# The cached files behind these three charts (import/comtrade_cri_*_goods_*_2025.rds) were built
# from Comtrade's public preview endpoint at HS 2-digit level, because the subscription key
# available at the time was rejected (HTTP 401). That endpoint returns codes without
# descriptions, so the chapter names were joined in from the other cached pulls in import/.
# Consequence: there is no HS4 detail for these three pairs, hence detail_n stays at 0.
p_cri_usa <- plot_trade_sankey("CRI", "USA", year = 2025, n = 12,
                               title = "Medical devices lead Costa Rica\u2013USA trade")
ggsave(file.path("export", "cri_usa_trade_sankey_2025.png"), p_cri_usa,
       width = 1700 / 72, height = 1050 / 72, dpi = 72, bg = "white")

p_cri_eu27 <- plot_trade_sankey("CRI", "EU27", year = 2025, n = 12,
                                title = "Medical devices and fruit dominate Costa Rica\u2013EU trade")
ggsave(file.path("export", "cri_eu27_trade_sankey_2025.png"), p_cri_eu27,
       width = 1700 / 72, height = 1050 / 72, dpi = 72, bg = "white")

# Exports to China are only 9% of the relationship, so that side gets fewer chapters in order to
# leave room for the import bands; the other two charts are balanced enough for one n.
p_cri_chn <- plot_trade_sankey("CRI", "CHN", year = 2025, n = c(4, 12),
                               title = "China sells electronics and cars, Costa Rica mostly medical devices")
ggsave(file.path("export", "cri_chn_trade_sankey_2025.png"), p_cri_chn,
       width = 1700 / 72, height = 1050 / 72, dpi = 72, bg = "white")

# Interactive versions: hovering a label scales it to the largest label size; the toolbar
# (top left) has zoom, fullscreen and PNG download.
cri_sankeys <- list(cri_usa = p_cri_usa, cri_eu27 = p_cri_eu27, cri_chn = p_cri_chn)
walk2(names(cri_sankeys), cri_sankeys, \(nm, p) {
  girafe(
    ggobj = p,
    width_svg = 1700 / 72, height_svg = 1050 / 72,
    options = list(
      opts_hover(css = "cursor: default;"),
      opts_toolbar(saveaspng = TRUE, pngname = paste0(nm, "_trade_sankey_2025")),
      opts_sizing(rescale = TRUE)
    )
  ) |>
    save_widget_slim(
      file.path("export", paste0(nm, "_trade_sankey_2025.html"))
    )
})

# plot_trade_sankey("BRA", "USA", 2024, n = 6)   # fewer categories on each side
# plot_trade_sankey("CHL", "EU27", n = 5)        # the EU is summed from its members

# ---- South America: Trump alignment map with on-map trade bars ----
# Alignment follows The Economist graphic dated November 2026. Edit the table to
# re-classify a country; the map picks it up directly.
sa_align <- tribble(
  ~iso,  ~country,      ~alignment,
  "ARG", "Argentine",   "Align\u00e9",
  "BOL", "Bolivie",     "Align\u00e9",
  "BRA", "Br\u00e9sil",      "Oppos\u00e9/critique",
  "CHL", "Chili",       "Align\u00e9",
  "COL", "Colombie",    "Align\u00e9",
  "ECU", "\u00c9quateur",     "Align\u00e9",
  "GUY", "Guyana",      "Align\u00e9",
  "PRY", "Paraguay",    "Align\u00e9",
  "PER", "P\u00e9rou",        "Align\u00e9",
  "SUR", "Suriname",    "Neutre",
  "URY", "Uruguay",     "Neutre",
  "VEN", "Venezuela",   "Align\u00e9"
)

align_cols <- c(
  "Align\u00e9"           = "#1F5FA8",
  "Neutre"           = "#F8D69B",
  "Oppos\u00e9/critique" = "#6E6E6E"
)
china_red <- "#E6392E"
bar_grey  <- "#B4B4B4"
map_bg    <- "#F5F4F0"

# Bottom-left corner of each mini chart, in degrees of lon/lat: Pacific side for
# the western countries, Atlantic side for the rest.
sa_inset_pos <- tribble(
  ~iso, ~ox,     ~oy,
  "COL", -89.0,   8.0,
  "ECU", -92.6,  -6.0,
  "PER", -89.0, -15.0,
  "BOL", -86.5, -21.0,
  "CHL", -84.0, -34.5,
  "BRA", -33.0,  -12.0,
  "PRY", -55.0, -21.4,
  "URY", -52.0, -38.5,
  "ARG", -63.0, -47.0
)

# Where each country name sits on the map; a dotted line runs from the name to
# the country's mini chart.
sa_label_pos <- tribble(
  ~iso,  ~lx,    ~ly,
  "COL", -72.8,   3.0,
  "ECU", -87.3,  -2.5,
  "PER", -74.0, -11.0,
  "BOL", -64.5, -17.0,
  "BRA", -52.0, -11.0,
  # Paraguay's name sits on Brazil with a pointer to the country
  "PRY", -49.5, -18.5,
  "CHL", -77.8, -29.4,
  "ARG", -64.5, -37.5,
  "URY", -47.6, -35.4
)

# Names that sit on the dark fill get white text, the rest dark text
sa_white_labels <- c("VEN", "COL", "PER", "BOL", "BRA", "ARG", "PRY")

# Countries with no mini chart, labelled on their own. txt_col follows the fill
# under the name: white on the dark "Aligned" blue, dark on the empty sea.
sa_plain_labels <- tribble(
  ~country,     ~ax,   ~ay,  ~lx,   ~ly,  ~txt_col,  ~hj,
  "Venezuela", -66.3,  8.2, -66.3,  8.2, "white",    0.5,
  # Suriname's name starts right of its vertical leader, clear of Guyana's line
  "Suriname",  -55.6,  4.8, -53.5,  8.4, "#1A1A1A",  0.5,
  "Guyana",    -59.1,  5.6, -58.4, 12.6, "#1A1A1A",  0.5
)

# top_trading_partners(): exports + imports with the n largest partners in the
# latest year a country reports. Same cleaning as plot_top_partners().
top_trading_partners <- function(iso, n = 3, start_year = 2000, end_year = 2025) {
  raw <- get_partner_trade(toupper(iso), start_year, end_year)
  d <- raw |>
    mutate(partner_desc = if_else(partner_desc == "Other Asia, nes", "Taiwan", partner_desc)) |>
    filter(!is.na(period), partner_iso != reporter_iso,
           !partner_desc %in% c("World", "Free Zones"),
           !str_detect(partner_desc, ", nes$")) |>
    mutate(year = as.integer(period),
           partner = if_else(partner_iso %in% eu27, "EU27", partner_desc)) |>
    summarise(value = sum(primary_value, na.rm = TRUE), .by = c(year, partner))

  latest <- max(d$year)
  d |>
    filter(year == latest) |>
    slice_max(value, n = n) |>
    mutate(iso = toupper(iso), year = latest)
}

# plot_sa_alignment(): map of South America coloured by alignment. With bars = TRUE
# each country's top 3 partners are drawn as a small column chart beside it, with
# China highlighted in red and the value in USD billions above each bar.
plot_sa_alignment <- function(bars = TRUE) {
  map_sf <- rnaturalearth::ne_countries(scale = "medium", continent = "South America",
                                        returnclass = "sf") |>
    filter(iso_a3 != "FLK") |>
    select(iso_a3, geometry) |>
    left_join(mutate(sa_align, alignment = factor(alignment, levels = names(align_cols))),
              by = c("iso_a3" = "iso"))

  # French Guiana is part of France in Natural Earth; cut it out and show it
  # unlabelled in light grey so the northern coast looks complete.
  french_guiana <- st_crop(
    rnaturalearth::ne_countries(scale = "medium", country = "France", returnclass = "sf")[, "geometry"],
    st_bbox(c(xmin = -55.5, xmax = -50, ymin = 1.5, ymax = 6.5), crs = 4326)
  ) |>
    filter(!st_is_empty(geometry))

  p <- ggplot() +
    geom_sf(data = map_sf, aes(fill = alignment), colour = "white", linewidth = 0.3) +
    geom_sf(data = french_guiana, fill = "#D9D6CF", colour = "white", linewidth = 0.3) +
    # Leaders for the names placed away from their country stop a little
    # short of the text, so they never touch the letters
    geom_segment(data = filter(sa_plain_labels, ay != ly),
                 aes(x = ax, y = ay, xend = ax, yend = ly - 1.7),
                 colour = "#4D4D4D", linewidth = 0.35) +
    geom_point(data = filter(sa_plain_labels, ay != ly), aes(ax, ay),
               colour = "#4D4D4D", size = 1.2) +
    geom_text(data = sa_plain_labels, aes(lx, ly, label = country, colour = txt_col, hjust = hj),
              size = 9, fontface = "bold") +
    # Curved lollipop from "\u00c9quateur" to Ecuador itself
    geom_curve(aes(x = -84.6, y = -1.2, xend = -78.8, yend = -1.8),
               curvature = -0.35, colour = "#4D4D4D", linewidth = 0.35,
               arrow = NULL) +
    geom_point(aes(-78.8, -1.8), colour = "#4D4D4D", size = 1.2) +
    # Straight lollipop from Bolivia's chart to the country itself
    geom_segment(aes(x = -75.5, y = -20.4, xend = -66.3, yend = -18.9),
                 colour = "#4D4D4D", linewidth = 0.35) +
    geom_point(aes(-66.3, -18.9), colour = "#4D4D4D", size = 1.2) +
    # Curved lollipop from below Paraguay's chart down to Asunci\u00f3n
    geom_curve(aes(x = -53.4, y = -23.4, xend = -56.6, yend = -24.9),
               curvature = -0.35, colour = "#4D4D4D", linewidth = 0.35,
               arrow = NULL) +
    geom_point(aes(-56.6, -24.9), colour = "#4D4D4D", size = 1.2) +
    # Lollipop from Uruguay's name to the country itself
    geom_segment(aes(x = -52.6, y = -34.6, xend = -55.2, yend = -32.9),
                 colour = "#4D4D4D", linewidth = 0.35) +
    geom_point(aes(-55.2, -32.9), colour = "#4D4D4D", size = 1.2)

  if (bars) {
    # Chart geometry in degrees: bar width, gap between bars, tallest bar height
    # Wider gaps than bar width leave room for the numbers above the bars
    bw <- 2.8; bgap <- 0.9; H <- 10.5

    bar_dat <- map(sa_inset_pos$iso, \(iso) top_trading_partners(iso, n = 3)) |>
      list_rbind() |>
      group_by(iso) |>
      mutate(rank = row_number()) |>
      ungroup() |>
      # One scale for every inset: divide by the global maximum, not by each
      # country's own, so bar heights compare across the map
      mutate(share = value / max(value)) |>
      left_join(sa_inset_pos, by = "iso") |>
      mutate(
        xmin = ox + (rank - 1) * (bw + bgap),
        xmax = xmin + bw,
        ymax = oy + share * H,
        val_lab = round(value / 1e9),
        # Short codes let the partner labels stand horizontally under the bars
        p_code = coalesce(
          countrycode::countrycode(partner, "country.name", "iso3c",
                                   custom_match = c(EU27 = "EU")),
          partner
        ),
        bar_col = if_else(partner == "China", china_red, bar_grey)
      )

    heads <- sa_inset_pos |>
      left_join(sa_label_pos, by = "iso") |>
      left_join(sa_align, by = "iso") |>
      mutate(txt_col = if_else(iso %in% sa_white_labels, "white", "#1A1A1A"),
             box_w = 3 * bw + 2 * bgap,
             # Leader runs from the name to the nearest point of the chart box,
             # so it stays as short as the layout allows
             xend = if_else(lx < ox, ox, ox + box_w),
             yend = pmax(oy, pmin(ly, oy + H)),
             # start the line just clear of the country name, like a lollipop stick
             xstart = lx + if_else(xend < lx, -1.3, 1.3))

    p <- p +
      geom_text(data = heads, aes(lx, ly, label = country, colour = txt_col),
                size = 9, fontface = "bold") +
      geom_rect(data = bar_dat, aes(xmin = xmin, xmax = xmax, ymin = oy, ymax = ymax),
                fill = bar_dat$bar_col, colour = NA) +
      geom_text(data = bar_dat, aes((xmin + xmax) / 2, ymax + 0.2, label = val_lab),
                vjust = 0, size = 5.2, fontface = "bold", colour = "#1A1A1A") +
      geom_text(data = bar_dat, aes((xmin + xmax) / 2, oy - 0.35, label = p_code),
                vjust = 1, size = 4.6, colour = "#404040")
  } else {
    # Without charts the countries still need their names
    p <- p +
      geom_text(data = left_join(sa_label_pos, sa_align, by = "iso") |>
                  mutate(txt_col = if_else(iso %in% sa_white_labels, "white", "#1A1A1A")),
                aes(lx, ly, label = country, colour = txt_col),
                size = 9, fontface = "bold")
  }

  p +
    scale_colour_identity() +
    scale_fill_manual(values = align_cols, name = NULL, na.value = map_bg) +
    coord_sf(crs = 4326, xlim = c(-99, -18), ylim = c(-58, 16.5), expand = FALSE) +
    labs(
      title = "Alignement politique avec Donald Trump",
      # The trade claim only makes sense on the version that carries the charts
      subtitle = "La <b style='color:#E6392E'>Chine</b> parmi les deux premiers partenaires commerciaux de chaque pays<br>(importations + exportations, milliards de dollars, 2025)",
      caption = "Source: UN Comtrade \u00b7 Carte: Philippe Decker"
    ) +
    bbplot::bbc_style() +
    theme(
      # BBC style is built for charts; drop the axes and gridlines a map
      # doesn't need
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.text.x = element_blank(),
      axis.text.y = element_blank(),
      # the graticule itself
      panel.grid = element_blank(),
      axis.ticks = element_blank(),
      axis.line = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      legend.direction = "horizontal",
      # More air above the legend, less below it so the map sits close
      legend.margin = margin(34, 0, 0, 0),
      legend.box.margin = margin(0, 0, -16, 0),
      legend.text = element_text(size = 16),
      legend.key.size = unit(0.6, "cm"),
      plot.title.position = "plot",
      plot.title = element_text(face = "bold", hjust = 0, size = 46, margin = margin(6, 0, 4, 8)),
      plot.subtitle = ggtext::element_markdown(hjust = 0, size = 26, colour = "grey30", margin = margin(0, 0, 0, 8)),
      plot.caption = element_text(colour = "grey40", hjust = 1, size = 18),
      plot.caption.position = "plot",
      plot.background = element_rect(fill = map_bg, colour = NA),
      panel.background = element_rect(fill = map_bg, colour = NA),
      plot.margin = margin(10, 10, 10, 10)
    )
}

# Per-facet ordering helpers (as in tidytext::reorder_within) so the bars are
# sorted by size inside every country panel rather than globally.
sa_reorder_within <- function(x, by, within, fun = sum, sep = "___") {
  stats::reorder(paste(x, within, sep = sep), by, FUN = fun)
}
sa_scale_y_reordered <- function(sep = "___") {
  scale_y_discrete(labels = \(x) sub(paste0(sep, ".*$"), "", x))
}

# plot_sa_top3_partners(): the same data as small-multiple bar charts, for a
# larger, easier-to-read version of the trade side. Same colours as the map.
plot_sa_top3_partners <- function(countries = c("BRA", "ARG", "COL", "CHL", "PER", "ECU", "BOL", "PRY"),
                                  n = 3, ncol = 4) {
  bars <- map(countries, top_trading_partners, n = n) |>
    list_rbind() |>
    mutate(panel = paste0(countrycode::countrycode(iso, "iso3c", "country.name"), " ", year),
           y = sa_reorder_within(as.character(partner), value, iso),
           bar_col = if_else(partner == "China", china_red, bar_grey))

  ggplot(bars, aes(value / 1e9, y)) +
    geom_col(width = 0.65, fill = bars$bar_col) +
    geom_text(aes(label = scales::label_number(accuracy = 1)(value / 1e9)),
              hjust = -0.15, size = 3.4, colour = "#222222", fontface = "bold") +
    facet_wrap(vars(panel), ncol = ncol, scales = "free") +
    sa_scale_y_reordered() +
    scale_x_continuous(expand = expansion(mult = c(0.02, 0.3)), labels = scales::label_number()) +
    labs(title = paste0("Top ", n, " trading partners"),
         subtitle = "Exports + imports in the latest year with data, USD billions",
         x = "USD billions", y = NULL, caption = "Source: UN Comtrade") +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      plot.title.position = "plot",
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(colour = "grey35"),
      axis.text.y = element_text(face = "bold", size = 9.5),
      strip.text = element_text(face = "bold", hjust = 0, size = 10),
      plot.caption = element_text(colour = "grey40"),
      plot.background = element_rect(fill = map_bg, colour = NA)
    )
}

# 1. Map with the mini column charts drawn on it
p_sa_map <- plot_sa_alignment()
ggsave(file.path("export", "sa_alignment_2026.png"), p_sa_map,
       width = 1400 / 72, height = 1200 / 72, dpi = 120, bg = map_bg)

# 2. Plain map, no trade bars
p_sa_map_plain <- plot_sa_alignment(bars = FALSE)
ggsave(file.path("export", "sa_alignment_2026_plain.png"), p_sa_map_plain,
       width = 1000 / 72, height = 1000 / 72, dpi = 120, bg = map_bg)

# 3. The trade side on its own, at a readable size
p_sa_bars <- plot_sa_top3_partners()
ggsave(file.path("export", "sa_top3_partners.png"), p_sa_bars,
       width = 1000 / 72, height = 520 / 72, dpi = 100, bg = map_bg)

# plot_sa_top3_partners(c("BRA", "ARG", "URY", "PRY"), ncol = 2)   # pick your own countries
# Move a mini chart by editing its ox/oy in sa_inset_pos, and its name in sa_label_pos.
