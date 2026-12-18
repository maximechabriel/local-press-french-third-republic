# TEMP DATA EVALUATION #####

library(dplyr)
library(tidyr)
library(stringr)
library(stringi)
library(ggplot2)
library(readr)
library(purrr)
library(scales)
library(jsonlite)

# 0. COMMON DATA #####

if (!file.exists("data/2_temp_data/fnd_travail.csv")) {
  setwd(sub("(.*Replication).*", "\\1", rstudioapi::getSourceEditorContext()$path))
}

out_dir = "2_analysis/production/figures"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

theme_eval = theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"),
        legend.position = "bottom")

## Summary table #####

stats_dep = read_csv("data/0_data_collection/Annuaires_stats/output/statistiques_journaux_departements.csv",
                     col_types = cols(.default = col_double(),
                                      departement = col_character()))

## Extracted entries #####

# Version de travail de la FND (écrite par 1b_fnd_cleanup.R) : elle garde le fichier OCR
# de chaque ligne (ocr_file) et les indicatrices de courant politique (pol_*), que la
# version clean n'a pas. year = année d'édition - 1.
pol_flags = c("pol_republican", "pol_centrist", "pol_socialist", "pol_conservative", "pol_monarchist",
              "pol_bonapartist", "pol_legitimist", "pol_orleanist", "pol_nationalist")
clean = read_csv("data/2_temp_data/fnd_travail.csv",
                 col_types = cols(.default = col_character()), na = c("", "NA")) %>%
  mutate(year = as.integer(year))

# 1. OCR ERROR RATE PER VARIABLE #####

## Data #####

annotations = list.files(list.dirs("2_analysis/ocr evaluation/annotator/annotations",
                                   recursive = FALSE),
                         pattern = "^[^_].*\\.csv$", full.names = TRUE) %>%
  map_dfr(~ read_csv(.x, col_types = cols(.default = col_character()),
                     na = character(), progress = FALSE) %>%
            mutate(stem = str_remove(basename(.x), "\\.csv$")))

manifest_text = paste(readLines("2_analysis/ocr evaluation/annotator/app/manifest.js",
                                warn = FALSE, encoding = "UTF-8"), collapse = "\n")
manifest = fromJSON(str_match(manifest_text, "(?s)window[.]MANIFEST[ ]*=[ ]*([{].*[}]);")[, 2],
                    simplifyDataFrame = FALSE)

pipeline = map_dfr(manifest$pages, function(page) {
  if (length(page$rows) == 0) return(NULL)
  map_dfr(page$rows, ~ as_tibble(lapply(.x, function(v)
    if (is.null(v)) NA_character_ else as.character(v)))) %>%
    mutate(stem = page$stem)
})

ocr_fields = c("ville", "titre", "periodicite", "prix_abonnement1", "prix_abonnement2",
               "prix_numero", "orientation_pol", "specialite", "redacteur", "directeur",
               "gerant", "imprimeur", "agence_pub", "prix_ann", "prix_recl", "tirage",
               "fondation", "description")

textual_fields = c("orientation_pol", "specialite", "redacteur", "directeur", "gerant",
                   "imprimeur", "agence_pub", "description")

annotated_cells = annotations %>%
  filter(row_source != "new") %>%
  select(stem, raw_row, all_of(ocr_fields)) %>%
  pivot_longer(all_of(ocr_fields), names_to = "variable", values_to = "annotated")

pipeline_cells = annotations %>%
  distinct(stem) %>%
  inner_join(pipeline, by = "stem", relationship = "many-to-many") %>%
  select(stem, raw_row, all_of(ocr_fields)) %>%
  pivot_longer(all_of(ocr_fields), names_to = "variable", values_to = "pipeline")

error_rate = inner_join(pipeline_cells, annotated_cells,
                        by = c("stem", "raw_row", "variable")) %>%
  mutate(across(c(pipeline, annotated),
                ~ na_if(str_squish(str_replace_all(
                    tolower(stri_trans_general(.x, "Latin-ASCII")), "[^a-z0-9;.]+", " ")), "")),
         edited = !((is.na(pipeline) & is.na(annotated)) |
                    (!is.na(pipeline) & !is.na(annotated) & pipeline == annotated)),
         group = ifelse(variable %in% textual_fields, "textual (pooled)", variable)) %>%
  group_by(group) %>%
  summarise(cells = n(), n_edited = sum(edited), error_rate = n_edited / cells,
            .groups = "drop")

error_rate_rows = n_distinct(paste(annotations$stem, annotations$raw_row)[annotations$row_source != "new"])
error_rate_pages = n_distinct(annotations$stem)

error_rate_colour = "#6CA0DC"

error_rate_labels = c(
  `textual (pooled)` = "Textual variables",
  titre              = "Titre",
  ville              = "Ville",
  periodicite        = "Périodicité",
  fondation          = "Fondation",
  tirage             = "Tirage",
  prix_abonnement1   = "Prix abonnement 1",
  prix_abonnement2   = "Prix abonnement 2",
  prix_numero        = "Prix au numéro",
  prix_ann           = "Prix annonce",
  prix_recl          = "Prix réclame")

## Graph #####

p1 = ggplot(error_rate, aes(x = reorder(group, error_rate), y = error_rate)) +
  geom_col(fill = error_rate_colour, alpha = 0.9) +
  geom_text(aes(label = percent(error_rate, 0.1)), hjust = -0.15, size = 3.2) +
  coord_flip() +
  scale_x_discrete(labels = error_rate_labels) +
  scale_y_continuous(labels = percent, limits = c(0, max(error_rate$error_rate) * 1.18)) +
  labs(x = NULL, y = NULL) +
  theme_eval

ggsave(file.path(out_dir, "ocr_error_rate_by_variable.jpg"), p1,
       width = 9, height = 4.5, dpi = 300)
if (interactive()) print(p1)

# 2. NEWSPAPERS PER VOLUME #####

## Data #####

entries_by_dep = clean %>%
  mutate(dep_key = str_squish(str_replace_all(
    tolower(stri_trans_general(str_split_i(ocr_file, "_", 2), "Latin-ASCII")), "[^a-z]+", " "))) %>%
  group_by(year, dep_key) %>%
  summarise(entries = n_distinct(newspaper_id), .groups = "drop")

table_by_dep = stats_dep %>%
  transmute(year = annee,
            dep_key = str_squish(str_replace_all(
              tolower(stri_trans_general(departement, "Latin-ASCII")), "[^a-z]+", " ")),
            table_total = total_journaux)

dep_compare = inner_join(table_by_dep, entries_by_dep,
                         by = c("year", "dep_key"))

volume_counts = dep_compare %>%
  group_by(year) %>%
  summarise(entries = sum(entries), table_total = sum(table_total), .groups = "drop") %>%
  pivot_longer(c(entries, table_total), names_to = "source", values_to = "count")

volume_counts_colours = c(entries = "#6CA0DC", table_total = "#B2DF8A")

## Graph #####

p2 = ggplot(volume_counts, aes(x = year, y = count, colour = source)) +
  geom_line(linewidth = 1.2, alpha = 0.85) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = volume_counts_colours,
                      labels = c(entries = "Content",
                                 table_total = "Summary table")) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Year", y = "Newspaper count", colour = NULL) +
  theme_eval

ggsave(file.path(out_dir, "entries_vs_table_counts.jpg"), p2,
       width = 9, height = 5.5, dpi = 300)
if (interactive()) print(p2)

# 3. DEPARTEMENT BY YEAR, THE TWO READINGS AGAINST EACH OTHER #####

## Data #####

dep_scatter_colour = "#6CA0DC"

## Graph #####

p3 = ggplot(dep_compare, aes(x = table_total, y = entries)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
  geom_point(alpha = 0.25, colour = dep_scatter_colour) +
  labs(x = "Summary table count", y = "Content count") +
  theme_eval

ggsave(file.path(out_dir, "entries_vs_table_departement_scatter.jpg"), p3,
       width = 7, height = 7, dpi = 300)
if (interactive()) print(p3)

# 4. POLITICAL ORIENTATION OVER TIME #####

## Data #####

spectrum = c(far_left   = "#A11C1C",
             left       = "#C73434",
             centre_left= "#E06A5A",
             centre     = "#F0A080",
             centre_soft= "#F5C9A8",
             right_soft = "#8FBBDD",
             right      = "#5B9BD5",
             right_hard = "#3C6FA8",
             far_right  = "#2B4C7E",
             far_right2 = "#2E2A52",
             far_right3 = "#4A3A6B",
             none       = "#BFBFBF")

table_colours = c(
  socialistes          = unname(spectrum["far_left"]),
  radicaux             = unname(spectrum["centre_left"]),
  republicains         = unname(spectrum["centre"]),
  progressistes        = unname(spectrum["centre_soft"]),
  republicains_moderes = unname(spectrum["centre_soft"]),
  conservateurs        = unname(spectrum["right"]),
  religieux            = unname(spectrum["right"]),
  monarchistes         = unname(spectrum["right_hard"]),
  orleanistes          = unname(spectrum["far_right"]),
  legitimistes         = unname(spectrum["far_right2"]),
  bonapartistes        = unname(spectrum["far_right3"]),
  divers               = unname(spectrum["none"]))

entry_colours = c(
  socialistes   = unname(spectrum["far_left"]),
  republicains  = unname(spectrum["centre"]),
  centristes    = unname(spectrum["centre_soft"]),
  conservateurs = unname(spectrum["right"]),
  monarchistes  = unname(spectrum["right_hard"]),
  orleanistes   = unname(spectrum["far_right"]),
  legitimistes  = unname(spectrum["far_right2"]),
  bonapartistes = unname(spectrum["far_right3"]),
  divers        = unname(spectrum["none"]))

table_cols = names(table_colours)
entry_cols = names(entry_colours)

orientation_cols = c("divers",
                     "socialistes", "radicaux", "republicains", "progressistes",
                     "republicains_moderes", "centristes", "conservateurs", "religieux",
                     "monarchistes", "orleanistes", "legitimistes", "bonapartistes")

orientation_labels = c(
  socialistes          = "Socialistes",
  progressistes        = "Républicains progressistes",
  radicaux             = "Radicaux",
  republicains         = "Républicains",
  republicains_moderes = "Républicains modérés",
  centristes           = "Centristes",
  conservateurs        = "Conservateurs",
  religieux            = "Religieux",
  monarchistes         = "Monarchistes",
  orleanistes          = "Orléanistes",
  legitimistes         = "Légitimistes",
  bonapartistes        = "Bonapartistes",
  divers               = "Divers, autres")

# Years are edition years - 1. The 1902/1903 and 1904/1905 directories are joint volumes: their
# bars (years 1902 and 1904) also cover the year before. No directory was published for 1906
# (year 1905): left empty. The 1889 directory (year 1888) has content but no summary table.
joint_volume_years = c(1902, 1904)

table_orientations = stats_dep %>%
  group_by(year = annee) %>%
  summarise(across(all_of(table_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(all_of(table_cols), names_to = "orientation", values_to = "newspapers") %>%
  filter(newspapers > 0)

entry_orientations = clean %>%
  mutate(across(all_of(pol_flags), ~ .x %in% "TRUE"),
         orientation = case_when(pol_legitimist   ~ "legitimistes",
                                 pol_socialist    ~ "socialistes",
                                 pol_orleanist    ~ "orleanistes",
                                 pol_bonapartist  ~ "bonapartistes",
                                 pol_monarchist   ~ "monarchistes",
                                 pol_republican   ~ "republicains",
                                 pol_conservative ~ "conservateurs",
                                 pol_centrist     ~ "centristes",
                                 TRUE             ~ "divers")) %>%
  count(year, orientation, name = "newspapers")

orientations = bind_rows(table_orientations %>% mutate(source = "Summary table"),
                         entry_orientations %>% mutate(source = "Content")) %>%
  filter(year >= min(stats_dep$annee)) %>%
  mutate(span = ifelse(year %in% joint_volume_years, 2, 1),
         orientation = factor(orientation, levels = orientation_cols),
         source = factor(source, levels = c("Summary table", "Content")))

## Graph #####

p4 = ggplot(orientations, aes(x = year - (span - 1) / 2, y = newspapers,
                              fill = orientation, width = span * 0.92)) +
  geom_col() +
  facet_wrap(~ source, ncol = 1) +
  scale_x_continuous(breaks = seq(1880, 1915, 5), minor_breaks = seq(1880, 1915, 5)) +
  scale_y_continuous(breaks = seq(0, 6000, 500)) +
  scale_fill_manual(values = c(table_colours, entry_colours),
                    labels = orientation_labels) +
  labs(x = "Year", y = "Newspapers", fill = NULL) +
  guides(fill = guide_legend(ncol = 1)) +
  theme_eval +
  theme(legend.position = "right",
        strip.text = element_blank(),
        axis.title = element_text(size = 19),
        axis.text = element_text(size = 14),
        legend.text = element_text(size = 16))

ggsave(file.path(out_dir, "table_orientations_stacked.jpg"), p4,
       width = 15, height = 7.5, dpi = 300)
if (interactive()) print(p4)
