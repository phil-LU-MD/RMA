# Reproduce (as far as the public data allows) the "Dónde se publicó" chart
# from https://x.com/jfigueres/status/2126769847610618357
# ---------------------------------------------------------------------------
# Why GKG and not the DOC API: the tweet reports coverage in 26 languages
# (135 Italy, 37 Turkey, 36 Greece). Google's GDELT DOC 2.0 API only surfaces
# English for an English phrase query (per-language queries returned 0 for
# Italian/Greek/Turkish). The GKG is what carries machine-translated coverage,
# so it is the table that can span languages: one row per processed article,
# with the source domain and, for translated docs, the source language.
#
# Finding: even so, this reconstruction (218 articles) does NOT match the
# tweet's ~855 or its Italian-heavy skew. The tweet's profile is most likely a
# bare "Albanese" query artefact -- "albanese" is the Italian/Turkish-neighbour
# word for "Albanian", so it drags in unrelated articles. Treat the numbers
# below as "GDELT coverage of the incident", not a replica of the tweet.
#
# Requires: bigrquery + a one-time browser login (`bq_auth()`), billed to a
# Google Cloud project with BigQuery enabled.

library(bigrquery)
library(dplyr)
library(stringr)
library(ggplot2)
library(bbplot)
library(patchwork)

billing <- "gdelt-515811"   # project that pays for the query compute

sql <- "
SELECT DocumentIdentifier, SourceCommonName, TranslationInfo
FROM `gdelt-bq.gdeltv2.gkg_partitioned`
WHERE _PARTITIONTIME BETWEEN TIMESTAMP('2026-11-26') AND TIMESTAMP('2026-11-28')
  AND ( LOWER(V2Persons) LIKE '%francesca albanese%'
        OR (LOWER(V2Persons) LIKE '%albanese%' AND LOWER(V2Locations) LIKE '%costa rica%') )
"
gkg <- bq_project_query(billing, sql) |> bq_table_download()

g <- gkg |>
  mutate(
    domain = str_remove(tolower(SourceCommonName), "^www\\."),
    # TranslationInfo looks like "srclc:ita;eng:..."; NA means English original
    srclang = ifelse(is.na(TranslationInfo), "eng",
                     sub(".*srclc:([a-z]+).*", "\\1", TranslationInfo))
  ) |>
  distinct(DocumentIdentifier, .keep_all = TRUE)

# Costa Rican outlets: .cr domains plus the main CR sites on .com
cr_domains <- c("nacion.com","delfino.cr","crhoy.com","teletica.com","elmundo.cr",
  "lateja.cr","elfinancierocr.com","elobservador.cr","diarioextra.com",
  "semanariouniversidad.com","semanariouniversidad.ucr.cr","ameliarueda.com","larepublica.net")
g <- g |> mutate(scope = if_else(str_detect(domain, "\\.cr$") | domain %in% cr_domains,
                                 "Costa Rica", "Fuera"))

lang_names <- c(eng="Inglés", fra="Francés", spa="Español", ron="Rumano", ita="Italiano",
  ell="Griego", tur="Turco", por="Portugués", deu="Alemán", heb="Hebreo", ara="Árabe",
  nld="Neerlandés", cat="Catalán", rus="Ruso", ind="Indonesio", jpn="Japonés")

message(nrow(g), " articles, ", n_distinct(g$domain), " domains; CR=",
        sum(g$scope == "Costa Rica"), " foreign=", sum(g$scope == "Fuera"))

top_out <- g |> filter(scope == "Fuera") |> count(domain, sort = TRUE) |>
  slice_head(n = 12) |> mutate(domain = reorder(domain, n))
lang_tab <- g |> count(srclang) |> mutate(lang = coalesce(lang_names[srclang], srclang)) |>
  arrange(desc(n)) |> mutate(lang = reorder(lang, n))

mk <- function(df, xcol, fill) ggplot(df, aes(n, .data[[xcol]])) +
  geom_col(fill = fill) +
  geom_text(aes(label = n), hjust = -0.2, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, .14))) +
  labs(x = NULL, y = NULL) + bbc_style() +
  theme(plot.title = element_blank(), plot.subtitle = element_blank())

combined <- mk(top_out, "domain", "#1D6FB8") + mk(lang_tab, "lang", "#E96400") +
  plot_annotation(
    title = "Cobertura de la entrada denegada de Francesca Albanese a Costa Rica",
    subtitle = sprintf("GDELT GKG · 26-28 nov 2026 · %d piezas, %d medios · izquierda: medios; derecha: idioma de origen",
                       nrow(g), n_distinct(g$domain)),
    theme = theme(plot.title = element_text(size = 11, face = "bold"),
                  plot.subtitle = element_text(size = 7, colour = "grey40")))

dir.create("Export", showWarnings = FALSE)
ggsave("Export/albanese_gkg.png", combined, width = 640 / 72, height = 450 / 72, dpi = 72, bg = "white")
