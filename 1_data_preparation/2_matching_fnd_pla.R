
# 2. APPARIEMENT FND - PLA (CROSSWALK)
# Relie les journaux de la FND aux notices de la PLA. Lancé par 0_main.R, après 1a et 1b.
#
# Entrées : data/3_final_data/pla_clean.csv (PLA) et fnd_clean.csv (FND).
# Sorties : data/3_final_data/crosswalk_fnd_pla.csv, table de correspondance entre
#   les deux bases (les lignes reliées seulement, pas de base fusionnée) ;
#   pla_mun_weights.csv, lignes PLA avec pla_mun_status et poids ;
#   crosswalk_echantillon_paires.xlsx, échantillon de paires à relire.
#
# MÉTHODE
#  [M1] unités : côté PLA, chaque ISSN x commune (num_issn, com_2014 ; un journal à 3
#       communes donne 3 unités, chacune avec ses années et son weight_mun dans la base) ;
#       côté FND, chaque newspaper_id (journal suivi d'une édition à l'autre en 1b).
#  [M2] Corse : les deux bases sont comparées sur department_code_2014 (2A / 2B), jamais
#       sur les codes d'époque (« 20 »). Ligne FND sans commune : département de
#       l'annuaire, « 20 » comparé à 2A et à 2B.
#  [M3] paires candidates : même département, année FND dans les années de l'unité PLA.
#  [M4] score de titre : title_score() de 1b_fnd_cleanup.R (le plus petit de
#       Jaro-Winkler et de Levenshtein rapporté à la longueur, espaces ignorés, « saint »
#       -> « st », titre qui commence l'autre = 0,05, au plus 2-3 lettres d'écart).
#  [M5] niveaux, du plus sûr au moins sûr, pour chaque paire (avec le titre FND le
#       plus proche, et « même commune » = l'une des communes FND des années communes) :
#         A  titre identique,              même commune
#         B  titre <= 0,05 (ou inclusion), même commune
#         C  titre <= 0,10,                même commune
#         D  titre identique,              autre commune du même département
#         E  titre <= 0,05,                commune inconnue dans l'annuaire
#       Titre d'un seul mot (« progres », « independant ») : niveaux A-C seulement.
#  [M6] une paire (unité PLA, journal FND) est retenue si elle a un niveau.
#  [M7] appariement : paires prises du meilleur niveau au moins bon, puis du plus grand
#       nombre d'années communes, puis de la plus petite distance. Une paire
#       retenue réserve ses années : dans une année, une ligne FND et une unité PLA ne
#       servent qu'une fois. Deux ISSN successifs (notice BnF scindée) peuvent ainsi être
#       reliés au même journal FND sur des années différentes, mais aucun doublon
#       journal x année n'est possible, et le résultat ne dépend pas de l'ordre des lignes.

# DATA #####

rd = function(f) read.csv(paste0(wd_path, "/data/3_final_data/", f), colClasses = "character",
                          fileEncoding = "UTF-8")
pla = rd("pla_clean.csv")
fnd = rd("fnd_clean.csv")
# clés préfixées dans les bases : noms courts dans ce script, préfixes remis à l'écriture
# des deux tables
pla = pla %>% rename(newspaper_mun_year_id = PLA_newspaper_mun_year_id)
fnd = fnd %>% rename(newspaper_year_id = FND_newspaper_year_id)

# unités PLA : une ligne par ISSN x commune (titre constant, années contiguës : vérifié)
units = pla %>%
  mutate(year = as.integer(year)) %>%
  group_by(num_issn, com_2014) %>%
  summarise(dep = first(department_code_2014), title_pla = first(title_clean),
            y_min = min(year), y_max = max(year), .groups = "drop") %>%
  mutate(unit = row_number())
stopifnot(!anyNA(units$dep), !any(units$dep == ""))

# lignes FND, avec leur département 2014 [M2]
fnd_rows = fnd %>%
  transmute(newspaper_year_id, newspaper_id, year = as.integer(year), title_fnd = title_clean,
            com_fnd = ifelse(com_2014 == "", NA, com_2014),
            dep = ifelse(department_code_2014 != "", department_code_2014,
                         str_pad(department_code_annuaire, 2, pad = "0"))) %>%
  filter(!is.na(title_fnd), title_fnd != "")
corse = fnd_rows$dep == "20"
fnd_rows = bind_rows(fnd_rows[!corse, ],
                     fnd_rows[corse, ] %>% mutate(dep = "2A"),
                     fnd_rows[corse, ] %>% mutate(dep = "2B"))

# SCORE DE TITRE (même title_score() que dans 1b_fnd_cleanup.R) #####

title_key <- function(x) str_replace_all(x, "\\bsainte?\\b", "st")
title_score <- function(a, b) {
  a = title_key(a); b = title_key(b)
  na_ = str_remove_all(a, " "); nb_ = str_remove_all(b, " ")
  lev = stringdist::stringdist(na_, nb_, method = "osa")
  s = pmin(stringdist::stringdist(na_, nb_, method = "jw"), lev / pmax(nchar(na_), nchar(nb_), 1))
  wa = str_count(a, " ") >= 1; wb = str_count(b, " ") >= 1
  na_w = str_count(a, " ") + 1; nb_w = str_count(b, " ") + 1
  inc_ok = function(s, l, ns, nl) startsWith(l, paste0(s, " ")) | (nl - ns <= 2) | str_detect(l, "\\breunis\\b")
  inc = (wa & str_detect(paste0(" ", b, " "), fixed(paste0(" ", a, " "))) & inc_ok(a, b, na_w, nb_w)) |
        (wb & str_detect(paste0(" ", a, " "), fixed(paste0(" ", b, " "))) & inc_ok(b, a, nb_w, na_w))
  inc[is.na(inc)] = FALSE
  lev_max = ifelse(pmax(nchar(na_), nchar(nb_)) >= 24, 3, 2)
  ifelse(s == 0, 0, ifelse(inc, pmin(s, 0.05), ifelse(lev <= lev_max, s, Inf)))
}

# PAIRES CANDIDATES ET NIVEAUX PAR ANNÉE [M3]-[M5] #####

cand = fnd_rows %>%
  inner_join(units, by = "dep", relationship = "many-to-many") %>%
  # l'année FND doit être une année de la notice PLA
  filter(year >= y_min, year <= y_max)
# un score par couple de titres distincts (beaucoup de paires partagent les mêmes titres)
tt = cand %>% distinct(title_fnd, title_pla)
tt$dist = title_score(tt$title_fnd, tt$title_pla)
cand = cand %>% left_join(tt, by = c("title_fnd", "title_pla"))
message("[M3] paires candidates (paire x année) : ", nrow(cand))

# UNE NOTE PAR PAIRE [M5] [M6] #####
# Chaque journal FND est comparé à la notice PLA avec UN titre : le plus proche de ses
# titres sur les années communes (à égalité, celui du plus grand nombre d'éditions).
# Niveau, distance et commune décrivent la paire, plus l'année. « Même commune » : la
# commune PLA est l'une des communes du journal dans l'annuaire sur les années communes.
cand = cand %>% semi_join(cand %>% filter(dist <= 0.10) %>% distinct(unit, newspaper_id),
                          by = c("unit", "newspaper_id"))
best_title = cand %>%
  count(unit, newspaper_id, title_fnd, dist, name = "n_ed") %>%
  arrange(unit, newspaper_id, dist, desc(n_ed), title_fnd) %>%
  distinct(unit, newspaper_id, .keep_all = TRUE) %>%
  select(unit, newspaper_id, match_title_fnd = title_fnd, match_dist_title = dist)
pairs = cand %>%
  group_by(unit, newspaper_id) %>%
  summarise(n_years = n_distinct(year), title_pla = first(title_pla),
            same_com = any(com_fnd == com_2014, na.rm = TRUE), com_known = any(!is.na(com_fnd)),
            .groups = "drop") %>%
  left_join(best_title, by = c("unit", "newspaper_id")) %>%
  mutate(one_word = !grepl(" ", match_title_fnd) | !grepl(" ", title_pla),
         match_tier = case_when(match_dist_title == 0 & same_com ~ "A",
                                match_dist_title <= 0.05 & same_com ~ "B",
                                match_dist_title <= 0.10 & same_com ~ "C",
                                one_word ~ NA_character_,
                                match_dist_title == 0 & com_known ~ "D",
                                match_dist_title <= 0.05 & !com_known ~ "E",
                                TRUE ~ NA_character_)) %>%
  filter(!is.na(match_tier)) %>%
  arrange(match_tier, desc(n_years), match_dist_title, unit, newspaper_id)
message("[M6] paires retenues avant appariement : ", nrow(pairs), " ; ",
        paste(names(table(pairs$match_tier)), table(pairs$match_tier), collapse = " ; "))

# APPARIEMENT, UNE FOIS PAR ANNÉE [M7] #####

rows_by_pair = cand %>%
  semi_join(pairs, by = c("unit", "newspaper_id")) %>%
  distinct(unit, newspaper_id, newspaper_year_id, .keep_all = TRUE) %>%
  split(paste(.$unit, .$newspaper_id))
used_fnd = new.env(hash = TRUE)    # « newspaper_year_id »
used_pla = new.env(hash = TRUE)   # « unit année »
keep = vector("list", nrow(pairs))
for (k in seq_len(nrow(pairs))) {
  r = rows_by_pair[[paste(pairs$unit[k], pairs$newspaper_id[k])]]
  kf = r$newspaper_year_id; kp = paste(r$unit, r$year)
  ok = !vapply(kf, exists, logical(1), envir = used_fnd, inherits = FALSE) &
       !vapply(kp, exists, logical(1), envir = used_pla, inherits = FALSE)
  if (!any(ok)) next
  for (x in kf[ok]) assign(x, TRUE, envir = used_fnd)
  for (x in kp[ok]) assign(x, TRUE, envir = used_pla)
  keep[[k]] = r[ok, c("newspaper_year_id", "newspaper_id", "year", "unit", "num_issn", "com_2014",
                      "com_fnd", "y_min", "y_max")] %>%
    mutate(match_tier = pairs$match_tier[k], match_dist_title = pairs$match_dist_title[k],
           match_same_com = as.integer(pairs$same_com[k]), match_title_fnd = pairs$match_title_fnd[k],
           match_title_pla = pairs$title_pla[k])
}
links = bind_rows(keep)
stopifnot(all(links$year >= links$y_min & links$year <= links$y_max))
links = links %>%
  mutate(year = as.character(year), match_dist_title = round(match_dist_title, 3)) %>%
  select(-unit, -y_min, -y_max)
stopifnot(!anyDuplicated(links$newspaper_year_id), !anyDuplicated(links[c("num_issn", "com_2014", "year")]))

# TABLE DE CORRESPONDANCE #####
# Seulement les lignes reliées : une ligne par ligne FND reliée, avec les deux identifiants
# d'observation (newspaper_year_id pour FND, newspaper_mun_year_id pour PLA) et les
# indicateurs de qualité ; journal, ISSN, année et communes se retrouvent par fusion.
crosswalk = links %>%
  left_join(pla %>% select(num_issn, com_2014, year, newspaper_mun_year_id),
            by = c("num_issn", "com_2014", "year")) %>%
  arrange(as.numeric(year), num_issn, com_2014) %>%
  # les titres comparés sont dans l'échantillon à relire
  transmute(newspaper_year_id, newspaper_mun_year_id, match_tier, match_dist_title, match_same_com)
stopifnot(!anyNA(crosswalk$newspaper_mun_year_id), !anyDuplicated(crosswalk$newspaper_mun_year_id))

# JOURNAUX PLA À PLUSIEURS COMMUNES, dans un fichier à part : toutes les lignes PLA
# (ISSN x commune x année) avec pla_mun_status :
#   1  l'observation est dans la table de correspondance
#   2  elle n'y est pas, mais une autre commune du même ISSN la même année, DANS LE
#      MÊME DÉPARTEMENT, y est : sans doute le lieu d'avant ou d'après un déménagement
#   0  sinon : rien de relié pour l'ISSN cette année, ou commune d'un autre département
# et weight_mun_crosswalk : 0 pour le statut 2 ; sinon 1 / nombre de communes de l'ISSN
# cette année hors statut 2 (= weight_mun quand aucune commune n'a le statut 2).
pla_mun = pla %>%
  select(newspaper_mun_year_id, num_issn, com_2014, year, department_code_2014, weight_mun) %>%
  left_join(links %>% distinct(num_issn, com_2014, year) %>%
              mutate(.lie = TRUE), by = c("num_issn", "com_2014", "year")) %>%
  mutate(.lie = !is.na(.lie)) %>%
  group_by(num_issn, year) %>%
  mutate(.n = n(), .dep_lie = list(unique(department_code_2014[.lie]))) %>%
  ungroup() %>%
  # 1 = reliée ; 2 = pas reliée, mais une autre commune de l'ISSN du MÊME
  # DÉPARTEMENT l'est cette année ; 0 = sinon (rien de relié pour l'ISSN cette année, ou
  # commune d'un autre département que la commune reliée)
  mutate(.meme_dep = mapply(`%in%`, department_code_2014, .dep_lie),
         pla_mun_status = case_when(.lie ~ 1L,
                                     .meme_dep ~ 2L,
                                     TRUE ~ 0L),
         .autre_dep = !.lie & lengths(.dep_lie) > 0 & !.meme_dep) %>%
  group_by(num_issn, year) %>%
  mutate(weight_mun_crosswalk = ifelse(pla_mun_status == 2, 0, 1 / sum(pla_mun_status != 2))) %>%
  ungroup()
message("[N7] communes non reliées d'un autre département que la commune reliée (statut 0) : ", sum(pla_mun$.autre_dep))
pla_mun = pla_mun %>%
  arrange(num_issn, as.numeric(year), com_2014) %>%
  # clé unique newspaper_mun_year_id ; num_issn, com_2014, year et weight_mun se retrouvent
  # par fusion avec la PLA
  select(newspaper_mun_year_id, pla_mun_status, weight_mun_crosswalk)

# VÉRIFICATIONS #####

stopifnot(nrow(pla_mun) == nrow(pla), setequal(pla_mun$newspaper_mun_year_id, pla$newspaper_mun_year_id))
.chk = pla_mun %>% left_join(pla %>% select(newspaper_mun_year_id, num_issn, year, weight_mun), by = "newspaper_mun_year_id")
stopifnot(abs((.chk %>% group_by(num_issn, year) %>% summarise(s = sum(weight_mun_crosswalk), .groups = "drop"))$s - 1) < 1e-9)
stopifnot(with(.chk %>% group_by(num_issn, year) %>% filter(!any(pla_mun_status == 2)) %>% ungroup(),
               all(abs(weight_mun_crosswalk - as.numeric(weight_mun)) < 1e-6)))
stopifnot(sum(pla_mun$pla_mun_status == 1) == nrow(crosswalk))
n_fnd = nrow(fnd); fy = unique(fnd$year)
f_in = pla %>% filter(year %in% fy)
n_lie = sum(paste(f_in$num_issn, f_in$com_2014, f_in$year) %in% paste(links$num_issn, links$com_2014, links$year))
message("[V] lignes FND reliées : ", nrow(links), " / ", n_fnd, " (", round(100 * nrow(links) / n_fnd, 1), " %)",
        " ; lignes PLA reliées (années de l'annuaire) : ", n_lie, " / ", nrow(f_in),
        " (", round(100 * n_lie / nrow(f_in), 1), " %)")
message("[V] par niveau : ", paste(names(table(links$match_tier)), table(links$match_tier), collapse = " ; "))
message("[V] journaux FND reliés : ", n_distinct(links$newspaper_id), " / ", n_distinct(fnd$newspaper_id),
        " ; ISSN reliés : ", n_distinct(links$num_issn), " / ", n_distinct(pla$num_issn))
message("[V] pla_mun_status : ", paste(names(table(pla_mun$pla_mun_status)), table(pla_mun$pla_mun_status), collapse = " ; "),
        " ; poids changés : ", sum(abs(.chk$weight_mun_crosswalk - as.numeric(.chk$weight_mun)) > 1e-6))

# SAVE #####

# mêmes noms de clés que dans les bases
crosswalk = crosswalk %>% rename(FND_newspaper_year_id = newspaper_year_id,
                                 PLA_newspaper_mun_year_id = newspaper_mun_year_id)
pla_mun = pla_mun %>% rename(PLA_newspaper_mun_year_id = newspaper_mun_year_id)
write.csv(crosswalk, paste0(wd_path, "/data/3_final_data/crosswalk_fnd_pla.csv"),
          row.names = FALSE, fileEncoding = "UTF-8", na = "")
write.csv(pla_mun, paste0(wd_path, "/data/3_final_data/pla_mun_weights.csv"),
          row.names = FALSE, fileEncoding = "UTF-8", na = "")

# échantillon à relire : 100 paires tirées au hasard par niveau, avec les titres et communes
set.seed(20261207)
lib = rd("communes_2014.csv") %>% select(com_2014, libelle_2014)
smp = links %>%
  group_by(newspaper_id, num_issn, com_2014_pla = com_2014, match_tier, match_dist_title, match_title_fnd) %>%
  summarise(years = paste(range(as.integer(year)), collapse = "-"), n_years = n(),
            com_2014_fnd = paste(unique(na.omit(com_fnd)), collapse = ";"), .groups = "drop") %>%
  group_by(match_tier) %>% slice_sample(n = 100) %>% ungroup() %>%
  left_join(fnd %>% group_by(newspaper_id) %>%
              summarise(title_fnd = paste(unique(title_raw), collapse = " | "),
                        years_fnd = paste(range(as.integer(year)), collapse = "-"), .groups = "drop"),
            by = "newspaper_id") %>%
  left_join(pla %>% group_by(num_issn) %>%
              summarise(title_pla = first(title_raw), title_pla_clean = first(title_clean),
                        years_pla = paste(range(as.integer(year)), collapse = "-"),
                        n_mun_pla = n_distinct(com_2014),
                        mun_all_pla = paste(sort(unique(libelle_2014)), collapse = " ; "), .groups = "drop"),
            by = "num_issn") %>%
  left_join(lib %>% rename(com_2014_pla = com_2014, mun_pla = libelle_2014), by = "com_2014_pla") %>%
  left_join(lib %>% rename(com_2014_fnd = com_2014, mun_fnd = libelle_2014), by = "com_2014_fnd") %>%
  transmute(match_tier, title_fnd, title_pla, match_title_fnd, title_pla_clean, mun_fnd, mun_pla,
            n_mun_pla, mun_all_pla, years_link = years, n_years_link = n_years, years_fnd, years_pla,
            match_dist_title, newspaper_id, num_issn, correct = "") %>%
  arrange(match_tier, match_dist_title)
writexl::write_xlsx(smp, paste0(wd_path, "/data/2_temp_data/crosswalk_echantillon_paires.xlsx"))
