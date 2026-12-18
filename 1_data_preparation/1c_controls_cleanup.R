
# 1c. VARIABLES DE CONTRÔLE COMMUNALES
# Construit les contrôles par commune 2014 (clé com_2014, Corse en 2A / 2B) et par année,
# 1870-1914 : résultats électoraux, population, alphabétisation, arrondissement.
# Entrées : data/1_raw_data/data_cage/ (élections, population, alphabétisation),
#   INSEE_administrative/shapefiles/, 1_data_preparation/lookup_tables/political_map.csv,
#   data/3_final_data/communes_2014.csv (écrite par 1a, qui doit tourner avant).
# Sortie : data/3_final_data/controls/control_dataset.csv.
# Lancé par 0_main.R.

all_years = 1870:1914

# Communes #####

# Table des communes 2014 écrite par 1a. Les codes gardent les lettres de la Corse (2A004).
communes = read.csv("data/3_final_data/communes_2014.csv",
                    colClasses = "character", fileEncoding = "UTF-8") %>%
  select(com_2014, libelle_2014, department_code_2014, arrondissement_code_2014)

# Paris est découpé en arrondissements municipaux (75101-75120) dans les fichiers
# Cagé-Piketty, et forme une seule commune (75056) dans le COG 2014. On les regroupe.
to_com_2014 = function(code) ifelse(grepl("^751[0-2][0-9]$", code), "75056", code)

# Elections #####

# un dossier par élection législative (leg1871fev_csv ... leg1914_csv)
leg_folders <- list.dirs("data/1_raw_data/data_cage", full.names = TRUE, recursive = FALSE) %>%
  basename() %>%
  keep(~ grepl("^leg", .))
read_election <- function(folder) {
  leg_path = file.path("data/1_raw_data/data_cage", folder)
  csv_file = list.files(leg_path, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
  df = data.table::rbindlist(lapply(csv_file, data.table::fread, showProgress = FALSE,
                                    colClasses = list(character = c("dep", "codecommune"))),   # codes en texte
                             use.names = TRUE, fill = TRUE)
  df$source = folder
  df$year = gsub("\\D", "", folder)
  df$election = dplyr::case_when(
    grepl("fev", folder)  ~ "legislatives fevrier",
    grepl("juil", folder) ~ "legislatives juillet",
    grepl("leg", folder)  ~ "legislatives",
    TRUE                  ~ NA_character_)
  df
}

n_election_cores = n_workers(length(leg_folders))
if (n_election_cores > 1) {
  election_cl = parallel::makeCluster(n_election_cores)
  parallel::clusterEvalQ(election_cl, {library(data.table); library(dplyr)})
  election_wd = getwd()
  parallel::clusterExport(election_cl, c("read_election", "election_wd"),
                          envir = environment())
  parallel::clusterEvalQ(election_cl, setwd(election_wd))
  election_tables = parallel::parLapply(election_cl, leg_folders, read_election)
  parallel::stopCluster(election_cl)
} else {
  election_tables = lapply(leg_folders, read_election)
}

elections_df = data.table::rbindlist(election_tables, use.names = TRUE, fill = TRUE) %>%
  as.data.frame()

elections_df = elections_df %>%
  filter(election == "legislatives") %>%
  rename(com_2014 = codecommune) %>%
  select(com_2014, year, inscrits, votants, exprimes,
         starts_with("pvoix")) %>%
  select(!ends_with("ratio")) %>%
  select(where(~ !all(is.na(.))))

var = read.csv("1_data_preparation/lookup_tables/political_map.csv")
var = var %>%
  filter(var_name %in% colnames(elections_df)) %>%
  select(-first_seen, -last_seen, -party_name)
mapping <- as.matrix(var %>% select(-var_name))
rownames(mapping) <- var$var_name
elections_df = elections_df %>%
  mutate(across(all_of(rownames(mapping)), ~ ifelse(is.na(.x), 0, .x)))
for (col in colnames(mapping)) {
  pretty_col = paste0("pol_", col)
  elections_df[[pretty_col]] = 0
  groups = var %>%
    filter(!!sym(col) == 1) %>%
    pull(var_name)
  for (group in groups) {
    elections_df[[pretty_col]] = elections_df[[pretty_col]] + elections_df[[group]]
  }
}
# Regroupement de Paris : parts pondérées par les exprimés, participation recalculée
# sur la somme des votants et des inscrits. Pour les autres communes, rien ne change.
elections_df = elections_df %>%
  mutate(com_2014 = to_com_2014(com_2014)) %>%
  group_by(com_2014, year) %>%
  summarise(across(starts_with("pol_"), ~ if (n() == 1) .x else sum(.x * exprimes) / sum(exprimes)),
            inscrits = sum(inscrits), votants = sum(votants), exprimes = sum(exprimes), .groups = "drop") %>%
  mutate(pol_participation = votants/inscrits) %>%
  # inscrits, votants et exprimes sont gardés : il faut les votants pour agréger les
  # parts de voix à l'arrondissement (4_analysis)
  select(com_2014, year, inscrits, votants, exprimes, starts_with("pol_"))

# Sociodem #####

popcommunes = read_csv("data/1_raw_data/data_cage/Taille_agglo_commune_csv/Taille_agglo_commune_csv/popcommunes.csv",
                       show_col_types = FALSE, col_types = cols(dep = "c", codecommune = "c"))
popcommunes = popcommunes %>%
  pivot_longer(
    cols = starts_with(c("pop", "popagglo", "percommu", "peragglo")),
    names_to = c(".value", "year"),
    names_pattern = "([a-z]+)(\\d+)"
  ) %>%
  mutate(com_2014 = to_com_2014(codecommune),
         pop = ifelse(pop == 0, NA, pop)) %>%
  group_by(com_2014, year) %>%
  summarise(pop = if (all(is.na(pop))) NA_real_ else sum(pop, na.rm = TRUE), .groups = "drop")

# Literacy #####

literacy = fread("data/1_raw_data/data_cage/Alphabetisation_csv/alphabetisationcommunes.csv",
                 encoding = "UTF-8", colClasses = list(character = c("dep", "codecommune")))
literacy = literacy %>%
  pivot_longer(cols = matches("\\d{4}$"),
               names_to = c(".value", "year"),
               names_pattern = "^(.*?)(\\d{4})$") %>%
  rename(com_2014 = codecommune) %>%   # après le pivot : « com_2014 » finit par 4 chiffres
  select(com_2014, year, peralpha)

# Arrondissement sf #####

# Le code d'arrondissement vient de la table des communes 2014, qui a les mêmes codes
# que le shapefile (2A1, 691, 751...) ; on n'en prend que le nom et la surface.
arrondissement_sf <- st_read("data/1_raw_data/INSEE_administrative/shapefiles/arrondissements-20131220-100m/arrondissements-20131220-100m.shp",
                             quiet = TRUE)
arrondissement_df = arrondissement_sf %>%
  st_drop_geometry() %>%
  transmute(arrondissement_code_2014 = insee_ar,
            arrondissement_name_2014 = nom,
            arrondissement_surface_km2 = surf_km2)

# Merging #####

geocontrol_dataset <- communes %>%
  cross_join(data.frame(year = as.character(all_years))) %>%
  left_join(elections_df, by = c("com_2014", "year")) %>%
  left_join(popcommunes, by = c("com_2014", "year")) %>%
  left_join(literacy, by = c("com_2014", "year")) %>%
  left_join(arrondissement_df, by = "arrondissement_code_2014") %>%
  mutate(year = as.integer(year)) %>%
  relocate(com_2014, year)
stopifnot(!anyDuplicated(geocontrol_dataset[c("com_2014", "year")]))
message("[K] ", nrow(geocontrol_dataset), " lignes ; communes ", n_distinct(geocontrol_dataset$com_2014),
        " ; avec élection (années d'élection) ", round(100 * mean(!is.na(geocontrol_dataset$pol_participation[geocontrol_dataset$year %in% elections_df$year])), 1),
        " % ; avec population ", round(100 * mean(!is.na(geocontrol_dataset$pop)), 1), " %")

# SAVE #####

data.table::fwrite(geocontrol_dataset,
                   file = "data/3_final_data/controls/control_dataset.csv",
                   quote = TRUE, na = "NA")
