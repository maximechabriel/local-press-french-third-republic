
# 1b. NETTOYAGE DE LA FND (Annuaire de la presse)
# Construit le panel FND à partir de l'OCR des annuaires : une ligne par journal x édition,
# avec un identifiant de journal suivi d'une édition à l'autre (newspaper_id).
# Entrées : data/1_raw_data/annuaire_ocr_outputs/ (annuaire_raw.csv, annuaire_raw_failed.csv),
#   INSEE_administrative/2014/, 1_data_preparation/lookup_tables/ (dep_map.csv,
#   missing_communes_map.csv et missing_communes_map_completed.csv, geo_mots.csv).
# Sortie : data/3_final_data/fnd_clean.csv, plus des fichiers de travail et de
#   contrôle dans le même dossier.
# Lancé par 0_main.R, dont il utilise wd_path, clean_title() et n_workers(). Les fichiers
# d'entrée ne sont jamais modifiés.

# DATA #####

# [A] fileEncoding = "UTF-8" : lecture des accents indépendante de la locale de la machine
failed_df = read.csv(paste0(wd_path, "/data/1_raw_data/annuaire_ocr_outputs/annuaire_raw_failed.csv"),
                     fileEncoding = "UTF-8")
df = read.csv(paste0(wd_path, "/data/1_raw_data/annuaire_ocr_outputs/annuaire_raw.csv"),
              fileEncoding = "UTF-8")

# CLEANUP #####

# table des départements lue une fois (utilisée deux fois plus bas)
dep_map = read.csv(paste0(wd_path, "/1_data_preparation/lookup_tables/dep_map.csv"), fileEncoding = "UTF-8")

# numéro de département d'un texte brut (même normalisation que plus bas)
dep_lookup <- function(x) {
  x = x %>% tolower() %>% gsub("\\p{Zs}", " ", ., perl = TRUE) %>% trimws() %>%
    iconv(from = "UTF-8", to = "ASCII//TRANSLIT")
  dep_map$dep_num[match(x, dep_map$raw_name)]
}

# remplacement des SUPRA : chaque SUPRA prend la valeur de la dernière ligne non
# SUPRA au-dessus. Si same_as est donné (le département), la ligne source doit avoir la
# même valeur de same_as, sinon NA. Un SUPRA sans rien au-dessus devient NA.
supra_fill <- function(x, same_as = NULL) {
  hit = !is.na(x) & x == "SUPRA"
  if (!any(hit)) return(x)
  src = seq_along(x)
  src[hit] = NA_integer_
  src = vctrs::vec_fill_missing(src, direction = "down")
  ok = hit & !is.na(src)
  if (!is.null(same_as)) ok = ok & !is.na(same_as) & !is.na(same_as[src]) & same_as[src] == same_as
  ok[is.na(ok)] = FALSE
  out = x
  out[ok] = x[src[ok]]
  out[hit & !ok] = NA_character_
  out
}

# RECALAGE DES COLONNES ------------------------------------------------------
# Mistral a parfois décalé des valeurs d'une ou deux colonnes, le plus souvent parce
# qu'une adresse contenant des virgules a été coupée en plusieurs colonnes
# (« Bévenot des Haussois, 116, rue du Bac »). On repère les lignes où une valeur n'a
# pas le bon type pour sa colonne (texte dans un prix, nombre dans une colonne texte,
# tirage < 1...) et, pour ces lignes seulement, on réattribue les cellules aux colonnes
# en gardant leur ORDRE : chaque cellule va dans une colonne à droite de la précédente,
# ou rejoint la même colonne texte (morceaux d'une adresse coupée). Parmi toutes les
# attributions possibles, on garde celle qui colle le mieux aux types attendus, avec
# une pénalité pour chaque colonne de déplacement (programmation dynamique). La ligne
# n'est modifiée que si le gain est net. Avant/après exportés pour contrôle.

recal_cols = c("periodicite", "prix_abonnement1", "prix_abonnement2", "prix_numero",
               "orientation_pol", "specialite", "redacteur", "directeur", "gerant",
               "imprimeur", "agence_pub", "prix_ann", "prix_recl", "tirage", "fondation",
               "description")
recal_type = c("PER", "AB", "AB", "NUM", rep("TXT", 7), "ANN", "ANN", "TIR", "FON", "DES")

unit_rx = "\\b(fr|frs|francs?|c|cent|centimes|cts?)\\b\\.?"
period_rx = paste0("quot|hebd|\\bheb|mens|trim|semest|annu|fois|jours|\\bjour\\b|semaine|",
                   "mois|irr[eé]g|dimanche|samedi|lundi|mardi|mercredi|jeudi|vendredi|",
                   "excepté|excepte|saison|été|hiver|paraît|parait")
pol_rx = paste0("r[eé]publi|conserv|radical|l[eé]gitim|bonapart|monarch|catholi|",
                "politi|lib[eé]ral|socialis|opportun|mod[eé]r|droite|gauche|royal|",
                # « orl[eé]anis » : « Orléans » (la ville) n'est pas un mot politique
                "orl[eé]anis|imp[eé]ria|nationalis|clérical|clerical|ind[eé]pendant")
agency_rx = "havas|agence|\\bag\\.|bullier|laffit|office|publicit|bureau|\\bbur\\.|\\brue\\b|place|boulevard|\\bbd\\b|avenue|quai|paris"

# une cellule est « numérique » si, une fois les unités (fr., c.) et les mots de liaison
# retirés, il ne reste que des chiffres et de la ponctuation
is_num_cell <- function(s) {
  t = str_replace_all(tolower(s), unit_rx, " ")
  t = str_replace_all(t, "\\b(et|a|à|en)\\b", " ")
  !is.na(s) & !str_detect(t, "[[:alpha:]]") & str_detect(t, "\\d")
}

# une valeur numérique : « 3 fr. 50 » -> 3.5 ; « 25 c. » -> 0.25 ; « 6 fr. » -> 6 ;
# « 0,25 » -> 0.25 ; fourchette « 1500-2000 » ou « 1500 à 2000 » -> 1750
parse_one <- function(s) {
  if (is.na(s)) return(NA_real_)
  s = str_trim(tolower(s))
  m = str_match(s, "^(\\d+)\\s*(?:fr|frs|francs?)\\.?\\s*(\\d{1,2})$")
  if (!is.na(m[1])) return(as.numeric(m[2]) + as.numeric(m[3]) / 100)
  nums = str_extract_all(s, "\\d+(?:[.,]\\d+)?")[[1]]
  if (length(nums) == 0) return(NA_real_)
  nums = suppressWarnings(as.numeric(str_replace(nums, ",", ".")))
  is_range = length(nums) == 2 && str_detect(s, "^\\D*[\\d.,]+\\s*(?:-|à|a|au)\\s*[\\d.,]+\\D*$")
  v = if (is_range) mean(nums) else nums[1]
  if (str_detect(s, "\\b(c|cent|centimes|cts?)\\b\\.?")) v = v / 100
  v
}
# plusieurs valeurs séparées par « ; » : la première (prix : celui du département) ou
# la moyenne (tirage)
parse_num <- function(x, how = c("first", "mean")) {
  how = match.arg(how)
  vapply(x, function(s) {
    if (is.na(s)) return(NA_real_)
    v = vapply(str_split(s, ";")[[1]], parse_one, numeric(1))
    v = v[!is.na(v)]
    if (length(v) == 0) NA_real_ else if (how == "first") v[1] else mean(v)
  }, numeric(1), USE.NAMES = FALSE)
}

# score d'une cellule dans chaque colonne (seule dans la colonne : sep ; ajoutée à la
# cellule précédente dans la même colonne texte : mrg)
cell_scores <- function(s) {
  num = is_num_cell(s)
  v = if (num) parse_num(s, "first") else NA_real_
  ls = tolower(s)
  yr = num && str_detect(s, "^\\s*1[6-9]\\d{2}\\s*\\.?\\s*$") && v >= 1600 && v <= 1914
  per = !num && str_detect(ls, period_rx)
  pol = !num && str_detect(ls, pol_rx)
  agy = !num && str_detect(ls, agency_rx)
  shortint = num && str_detect(s, "^\\s*\\d{1,4}\\s*$")
  sep = mrg = rep(-Inf, length(recal_cols))
  for (j in seq_along(recal_cols)) {
    ty = recal_type[j]; cl = recal_cols[j]
    sep[j] = switch(ty,
      PER = if (per) 3 else if (num) -3 else 0.5,
      AB  = if (!num) -3 else if (is.na(v)) -1 else if (v >= 1 && v <= 200) 2 else if (v < 1) 0.2 else -1,
      NUM = if (!num) -3 else if (is.na(v)) -1 else if (v <= 2) 2 else if (v <= 50) 0.5 else -1,
      TXT = if (num) -1.5 else 1 + (if (pol && cl == "orientation_pol") 1.5 else 0) +
                               (if (agy && cl %in% c("imprimeur", "agence_pub")) 0.8 else 0) -
                               (if (per) 0.8 else 0),
      ANN = if (!num) -3 else if (is.na(v)) -1 else if (v <= 5) 2 else if (v <= 100) 0.5 else -1.5,
      TIR = if (!num) -3 else if (is.na(v)) -1 else if (yr) 1.2 else if (v >= 20) 2 else if (v >= 1) 0 else -2,
      FON = if (yr) 2.5 else if (num) -1 else 0,
      DES = if (num) -1 else 1)
    mrg[j] = switch(ty,
      PER = if (per) 2.5 else if (num) -Inf else 0.3,
      TXT = if (!num) 0.7 + (if (agy && cl %in% c("imprimeur", "agence_pub")) 0.5 else 0)
            else if (shortint) 0.3 else -Inf,
      DES = if (!num) 0.7 else if (shortint) 0.3 else -Inf,
      -Inf)
  }
  list(sep = sep, mrg = mrg)
}

# une ligne viole-t-elle les types attendus ?
row_violation <- function(d) {
  num = lapply(d[recal_cols], is_num_cell)
  has = lapply(d[recal_cols], function(x) !is.na(x))
  v_tir = parse_num(ifelse(num$tirage, d$tirage, NA), "first")
  v_ann = pmax(parse_num(ifelse(num$prix_ann, d$prix_ann, NA), "first"),
               parse_num(ifelse(num$prix_recl, d$prix_recl, NA), "first"), na.rm = TRUE)
  fon_year = str_detect(d$fondation, "^\\s*1[6-9]\\d{2}\\s*\\.?\\s*$")
  bad = num$periodicite | num$description
  for (cl in c("prix_abonnement1", "prix_abonnement2", "prix_numero", "prix_ann", "prix_recl", "tirage"))
    bad = bad | (has[[cl]] & !num[[cl]])
  for (cl in recal_cols[recal_type == "TXT"]) bad = bad | num[[cl]]
  bad = bad | (!is.na(v_tir) & v_tir < 1) | (!is.na(v_ann) & v_ann > 100) |
    (num$fondation & !(fon_year %in% TRUE))
  bad
}

# meilleure attribution des cellules non vides d'une ligne (programmation dynamique)
realign_row <- function(vals) {
  idx = which(!is.na(vals)); n = length(idx); m = length(recal_cols)
  if (n == 0) return(list(vals = vals, gain = 0))
  sc = lapply(vals[idx], cell_scores)
  pen = function(i, j) 0.25 * abs(j - idx[i])
  orig = sum(vapply(seq_len(n), function(i) sc[[i]]$sep[idx[i]], numeric(1)))
  dp = matrix(-Inf, n, m); bp = matrix(NA_integer_, n, m); mg = matrix(FALSE, n, m)
  for (j in 1:m) dp[1, j] = sc[[1]]$sep[j] - pen(1, j)
  if (n > 1) for (i in 2:n) for (j in 1:m) {
    best = -Inf; arg = NA_integer_; merged = FALSE
    if (j > 1) { k = which.max(dp[i - 1, 1:(j - 1)]); best = dp[i - 1, k] + sc[[i]]$sep[j]; arg = k }
    mv = dp[i - 1, j] + sc[[i]]$mrg[j]
    if (mv > best) { best = mv; arg = j; merged = TRUE }
    dp[i, j] = best - pen(i, j); bp[i, j] = arg; mg[i, j] = merged
  }
  j = which.max(dp[n, ]); best = dp[n, j]
  assign_to = integer(n); assign_to[n] = j
  if (n > 1) for (i in n:2) { assign_to[i - 1] = bp[i, assign_to[i]] }
  out = rep(NA_character_, m)
  for (k in unique(assign_to)) out[k] = paste(str_trim(vals[idx[assign_to == k]]), collapse = ", ")
  names(out) = names(vals)
  list(vals = out, gain = best - orig)
}

realign_columns <- function(d, export_path) {
  d = as.data.frame(d)
  flag = which(row_violation(d))
  avant = d[flag, c("file", "file_row_id", "titre", recal_cols)]
  d$recalage = FALSE
  for (r in flag) {
    vals = unlist(d[r, recal_cols]); vals = setNames(as.character(vals), recal_cols)
    res = realign_row(vals)
    if (res$gain > 0.5) { d[r, recal_cols] = as.list(res$vals); d$recalage[r] = TRUE }
  }
  apres = d[flag, c("recalage", recal_cols)]
  names(avant)[-(1:3)] = paste0(recal_cols, "_avant")
  names(apres)[-1] = paste0(recal_cols, "_apres")
  write.csv(cbind(avant, apres), export_path, row.names = FALSE, fileEncoding = "UTF-8")
  message("[B12] lignes signalées : ", length(flag), " ; recalées : ", sum(d$recalage))
  tibble::as_tibble(d)
}

clean_df = failed_df %>%
  bind_rows(df) %>%
  # titres « supra » supprimés dans les deux bases (raw en contient 78). is.na(titre)
  # garde les lignes sans titre.
  filter(is.na(titre) | tolower(titre) != "supra") %>%
  # correction Colombier -> Angers, après l'empilement (les 5 lignes concernées sont dans raw)
  mutate(ville = ifelse((ville == "Colombier") & (departement == "Maine-et-Loire"), "Angers", ville)) %>%
  mutate(file_page_number = str_split(file, "_", simplify = TRUE)[,3] %>% as.integer(),
         across(everything(), ~{x=.x;x[x %in% c("nan","<NA>", "None", "NA", "NaN")]<-NA;x})) %>%
  # suppression des lignes vides : toutes les colonnes de contenu sont NA (on ne
  # teste pas file_row_id, file, year, Page, file_page_number, toujours remplies).
  # Faite ici, AVANT les SUPRA et le remplissage des villes, sinon une ligne vide
  # reçoit une ville et n'est plus « vide ».
  filter(!if_all(-c(file_row_id, file, year, Page, file_page_number), is.na)) %>%
  # recalage des colonnes décalées (voir plus haut) ; avant/après exportés.
  # Ajoute la colonne recalage (TRUE si la ligne a été recalée).
  realign_columns(paste0(wd_path, "/data/2_temp_data/fnd_recalage.csv")) %>%
  # titre brut, tel que sorti de l'OCR (avec l'article, majuscules, accents) ;
  # titre reste la version nettoyée par clean_title()
  mutate(titre_brut = titre, .before = titre) %>%
  # tri dans l'ordre de lecture de l'annuaire. Page = page de DÉBUT du département
  # dans l'annuaire (la même pour tous ses fichiers) : elle donne l'ordre des
  # départements. Puis numéro de page EN NOMBRE (et non en texte, où la page 10 suit la
  # page 0), puis ligne.
  # Les départements-années sans Page (66) sont mis à part et traités seuls (voir bloc).
  mutate(dep_file = str_split(file, "_", simplify = TRUE)[,2]) %>%
  group_by(year, dep_file) %>%
  mutate(dep_start = suppressWarnings(min(Page, na.rm = TRUE))) %>%
  ungroup() %>%
  mutate(dep_start = ifelse(is.finite(dep_start), dep_start, NA),
         bloc = ifelse(is.na(dep_start), paste(year, dep_file), as.character(year))) %>%
  arrange(year, is.na(dep_start), dep_start, dep_file, file_page_number, file_row_id) %>%
  # SUPRA = « même valeur que la ligne du dessus ». La page étant lue seule, la
  # première ligne d'une page est souvent un SUPRA qui renvoie à la page précédente.
  # Le remplacement se fait dans l'ordre de lecture de toute l'année, à travers les
  # pages ET les fichiers : la fin d'un département est parfois en haut du premier
  # fichier du département suivant (ex. journaux du Nord dans le fichier Oise).
  # 1) le département : SUPRA -> valeur du dessus (en tête d'année : NA) ;
  # 2) la ville : SUPRA -> ville du dessus, SEULEMENT si la ligne du dessus est du même
  #    département (lu, sinon celui du fichier). Sinon NA : un journal n'hérite jamais
  #    de la ville d'un autre département.
  # Un SUPRA prend la valeur du dessus TELLE QU'ELLE EST.
  # origine de la ville, gardée pour l'étape C : ville_source = « ecrite » (lue
  # sur la ligne), « supra » ou « remplie » (vide, complétée par la ligne du dessus) ;
  # ville_meme_page = TRUE si la ville vient de la même page (fichier) que la ligne.
  # Une ville héritée d'une AUTRE page est peu sûre : la page 0 d'un fichier contient
  # souvent la fin du département précédent, étiquetée du département du fichier, et
  # la page qui portait le nom de la première ville du département manque parfois
  # (1883 Pyrénées-Orientales : les journaux de Perpignan héritaient de « Lourdes »).
  mutate(ville_source = case_when(is.na(ville) ~ "remplie", ville == "SUPRA" ~ "supra", TRUE ~ "ecrite"),
         .vfile = case_when(is.na(ville) ~ NA_character_, ville == "SUPRA" ~ "SUPRA", TRUE ~ file)) %>%
  group_by(bloc) %>%
  mutate(departement = supra_fill(departement),
         dep_key = dep_lookup(departement),
         dep_key = ifelse(is.na(dep_key), dep_lookup(dep_file), dep_key),
         ville = supra_fill(ville, dep_key),
         .vfile = supra_fill(.vfile, dep_key)) %>%
  # ville vide = ville non répétée : remplie vers le bas dans le même département
  # (et le même bloc), à travers les pages.
  # Le remplissage vers le haut ne sert qu'en dernier recours, aux premières
  # lignes d'un département qui n'ont pas de ville.
  group_by(bloc, dep_key) %>%
  fill(ville, .vfile, .direction = "down") %>%
  fill(ville, .vfile, .direction = "up") %>%
  ungroup() %>%
  mutate(ville_meme_page = !is.na(.vfile) & .vfile == file) %>%
  select(-dep_start, -bloc, -dep_key, -.vfile) %>%
  mutate(
    # décalage de colonnes : la description se retrouve parfois dans fondation.
    # On la recopie dans description (si elle est vide) dès que fondation contient des
    # lettres, même avec une année dedans (« A cessé de paraître le 1er décembre 1880 ») :
    # fondation devient ensuite purement numérique, ce texte serait sinon perdu.
    description = ifelse(is.na(description) & !is.na(fondation) &
                           str_detect(fondation, "[[:alpha:]]"),
                         fondation, description)) %>%
  # Recoding year
  mutate(year_annuaire = year,
         year = year-1,
         # [B-titre] titre_brut est exclu de la normalisation (comme description)
         across(-c(description, titre_brut, recalage, ville_meme_page), ~ tolower(as.character(.))), # Uniform data content to avoid common ocr heterogeneity
         # ligatures : iconv(ASCII//TRANSLIT) sous Windows donne « o » pour « œ »
         # (« œuvres » -> « ouvres », « Paimbœuf » -> « paimbouf ») ; remplacées avant
         across(-c(description, titre_brut, recalage, ville_meme_page), ~ str_replace_all(., c("œ" = "oe", "æ" = "ae"))),
         # espaces Unicode (ex. espace fine U+2009) -> espace normale, sinon
         # iconv(ASCII//TRANSLIT) les transforme en « ? »
         across(-c(description, titre_brut, recalage, ville_meme_page), ~ gsub("\\p{Zs}", " ", ., perl = TRUE)),
         across(-c(description, titre_brut, recalage, ville_meme_page), ~ trimws(.)),
         across(-c(description, titre_brut, recalage, ville_meme_page), ~ ifelse(. == "", NA, .)),
         across(-c(description, titre_brut, recalage, ville_meme_page), ~ iconv(., from = "UTF-8", to = "ASCII//TRANSLIT")),
         # Newspaper titles standardisation
         titre = clean_title(titre),
         # City names standardisation
         ville = clean_ville(ville)) %>%
  # CONVERSION NUMÉRIQUE, tout en FRANCS ----------------------------------------
  # « 25 c. » -> 0.25 ; « 3 fr. 50 » -> 3.5 ; fourchette « 1500-2000 » -> 1750 ;
  # plusieurs valeurs « a;b » : la première pour les prix (prix du département), la
  # moyenne pour le tirage. Une valeur non lisible devient NA.
  mutate(across(c(prix_abonnement1, prix_abonnement2, prix_numero, prix_ann, prix_recl),
                ~ parse_num(., "first")),
         tirage = parse_num(tirage, "mean")) %>%
  mutate(
    # abonnements (annuels) : < 1 franc, c'est un prix au numéro mal placé -> prix_numero
    # s'il est vide ; > 200 francs, valeur absurde (tirage décalé) -> NA
    # un prix de 0 = journal GRATUIT (vérifié dans les PDF : bulletins de syndicat,
    # feuilles d'annonces, bulletins paroissiaux) : 0 est gardé, ni déplacé ni mis à NA
    prix_numero = ifelse(is.na(prix_numero) & (prix_abonnement1 > 0 & prix_abonnement1 < 1) %in% TRUE, prix_abonnement1, prix_numero),
    prix_abonnement1 = ifelse((prix_abonnement1 > 0 & prix_abonnement1 < 1) | prix_abonnement1 > 200, NA, prix_abonnement1),
    prix_numero = ifelse(is.na(prix_numero) & (prix_abonnement2 > 0 & prix_abonnement2 < 1) %in% TRUE, prix_abonnement2, prix_numero),
    prix_abonnement2 = ifelse((prix_abonnement2 > 0 & prix_abonnement2 < 1) | prix_abonnement2 > 200, NA, prix_abonnement2),
    # prix au numéro : de 5 à 50 ce sont des centimes (ex. 42 -> 0,42 F) ; > 50 -> NA ;
    # 0 gardé (journal gratuit)
    prix_numero = case_when(prix_numero >= 5 & prix_numero <= 50 ~ prix_numero / 100,
                            prix_numero > 50 ~ NA_real_,
                            TRUE ~ prix_numero),
    # annonces, réclames (prix à la ligne) : 5 à 100 sont des centimes ; > 100 -> NA
    across(c(prix_ann, prix_recl), ~ case_when(. >= 5 & . <= 100 ~ . / 100,
                                               . > 100 ~ NA_real_,
                                               TRUE ~ .)),
    # tirage : entier, < 1 absurde -> NA
    tirage = ifelse(tirage < 1, NA, round(tirage)),
    # fondation : numérique, une année à 4 chiffres entre 1600 et 1914 (si plusieurs
    # années « 1859;1860 », la première) ; tout le reste -> NA (le texte éventuel a été
    # recopié dans description plus haut)
    fondation = as.numeric(str_match(fondation, "^\\s*(\\d{4})\\s*\\.?\\s*(?:;.*)?$")[, 2]),
    fondation = ifelse(fondation >= 1600 & fondation <= 1914, fondation, NA),
    # périodicité « supra » : supprimée (pas remplacée par la valeur du dessus)
    periodicite = ifelse(str_detect(periodicite, "^\\s*supra\\W*$") %in% TRUE, NA, periodicite),
    # colonnes texte : il ne doit plus rester de valeur purement numérique -> NA
    across(c(periodicite, orientation_pol, specialite, redacteur, directeur, gerant,
             imprimeur, agence_pub), ~ ifelse(is_num_cell(.), NA, .))) %>%
  # Fixing département names with custom built dictionary
  rename(dep = departement) %>%
  left_join(dep_map %>% select(raw_name, dep_num) %>% rename(dep = raw_name),
            relationship = "many-to-one", by = "dep") %>%
  # numéro du département d'après le nom du fichier
  left_join(dep_map %>% select(raw_name, dep_num_file = dep_num) %>% rename(dep_file = raw_name),
            relationship = "many-to-one", by = "dep_file")

# désaccords entre le département lu par Mistral et celui du fichier : exportés pour
# être tranchés à la main ; en attendant, le département lu est gardé.
write.csv(clean_df %>%
            filter(!is.na(dep_num), !is.na(dep_num_file), dep_num != dep_num_file) %>%
            select(file, file_row_id, titre, ville, dep, dep_num, dep_file, dep_num_file),
          file = paste0(wd_path, "/data/2_temp_data/fnd_dep_desaccords.csv"),
          row.names = FALSE)

clean_df = clean_df %>%
  # numéro manquant (département absent de dep_map, ex. « alger » ou texte parasite) :
  # on prend celui du fichier. Ces lignes étaient supprimées en fin de script.
  mutate(dep_num = ifelse(is.na(dep_num), dep_num_file, dep_num)) %>%
  select(-dep, -dep_file, -dep_num_file) %>%
  # commentaire corrigé (code inchangé) : pour un même (titre, année, département),
  # s'il n'y a qu'UNE seule ville non vide, elle est recopiée sur les lignes sans ville.
  # S'il y a plusieurs villes différentes, rien n'est modifié.
  group_by(titre, year, dep_num) %>%
  mutate(ville = if (n_distinct(na.omit(ville)) == 1)
    na.omit(ville)[1]
    else ville) %>%
  ungroup() %>%
  mutate(annuaire_id_yn = rownames(.))

## COMMUNES MATCH #####

# la Seine (75) est supprimée entièrement, banlieue comprise
clean_df = clean_df %>% filter(!(dep_num %in% 75))

# Communes INSEE 2014. chef_lieu (CHEFLIEU) : 0 aucun, 1 canton, 2 sous-préfecture,
# 3 préfecture, 4 préfecture de région ; il sert à départager des candidats ex aequo
# (les journaux sont surtout dans les chefs-lieux).
communes = read.csv(paste0(wd_path, "/data/1_raw_data/INSEE_administrative/2014/comsimp2014.csv"),
                    fileEncoding = "UTF-8", colClasses = "character")
names(communes) <- sub("\\..*$", "", names(communes))
communes = communes %>%
  transmute(ville = NCCENR,
            dep_insee = ifelse(DEP %in% c("2A", "2B"), "20", suppressWarnings(as.character(as.numeric(DEP)))),
            # code INSEE tel quel : la Corse reste 2A / 2B (2A004 Ajaccio), comme le
            # fichier INSEE et la PLA
            com = paste0(str_pad(DEP, 2, pad = "0"), str_pad(COM, 3, pad = "0")),
            arrondissement = as.integer(AR),
            chef_lieu = as.integer(CHEFLIEU),
            nom = clean_ville(ville)) %>%
  distinct(com, .keep_all = TRUE)

# départements dont le territoire de 1871-1914 est aujourd'hui découpé :
# Seine-et-Oise (78) -> Yvelines 78, Essonne 91, Val-d'Oise 95, et les communes passées
# en 1968 dans les Hauts-de-Seine 92, la Seine-Saint-Denis 93, le Val-de-Marne 94
# (Saint-Cloud, Le Raincy...) ;
# Haut-Rhin (68), en pratique le Territoire de Belfort pendant la période -> 68 et 90.
cand_deps <- function(d) switch(d, "78" = c("78", "91", "95", "92", "93", "94"),
                                "68" = c("68", "90"), d)

# anciens noms et communes fusionnées depuis 1914, « département|nom normalisé »
# (comme par clean_ville) -> nom actuel. À compléter si besoin.
anciens_noms = c("30|alais" = "ales", "34|cette" = "sete",
                 "51|chalons sur marne" = "chalons en champagne", "12|milhau" = "millau",
                 "26|nions" = "nyons", "8|mezieres" = "charleville mezieres",
                 "35|st servan" = "st malo", "33|cauderan" = "bordeaux", "33|bastide" = "bordeaux",
                 "52|vassy" = "wassy", "8|vals" = "vals bains", "61|laigle" = "aigle",
                 "22|quingamp" = "guingamp", "78|gorbeil" = "corbeil essonnes",
                 "87|st jussien" = "st junien", "1|pugeieu" = "pugieu",
                 "88|flombieres" = "plombieres bains", "3|gusset" = "cusset",
                 "8|nouzon" = "nouzonville", "24|monpont sur isle" = "montpon menesterol",
                 "24|monp sur isle" = "montpon menesterol", "35|parame" = "st malo",
                 "84|montfavet" = "avignon", "59|st pol sur mer" = "dunkerque",
                 "62|paris plage" = "touquet paris plage",
                 # Hénin-Liétard = Hénin-Beaumont ; Barneville-sur-Mer = Barneville-Carteret (le flou donnait
                 # Bréville-sur-Mer) ; « brives » -> Brive-la-Gaillarde (règle 2, début)
                 "62|henin lietard" = "henin beaumont",
                 "50|barneville sur mer" = "barneville carteret",
                 "19|brives" = "brive")

# rattachements automatiques vérifiés à la main et REJETÉS (« département|nom ») :
# la ville reste sans commune
rejets_communes = c("17|seudre")   # Seudre (fleuve) -> Seure : faux

# villes hors de France (Monaco, rangé dans les Alpes-Maritimes) : jamais rattachées
# à une commune (methode « 0_hors_france ») ; le journal est marqué hors_france en D9
hors_france_noms = c("monaco", "monte carlo")

# noms de département : une « ville » égale au nom du département de la ligne est
# une erreur de Mistral (ex. « vienne » dans la Vienne), on ne la rattache pas ailleurs
dep_noms = dep_map %>% filter(!is.na(dep_num)) %>%
  transmute(key = paste0(dep_num, "|", clean_ville(raw_name))) %>% pull(key)

# RÈGLES D'APPARIEMENT, dans l'ordre (la première qui trouve gagne). Le nom de
# l'annuaire est normalisé par clean_ville (minuscules, sans accents ni articles,
# saint -> st), « et » est retiré, et les anciens noms ci-dessus sont remplacés.
# Trois niveaux de département :
#   D0 = le département de la ligne (avec ses équivalents actuels, cf. cand_deps) ;
#   D1 = les départements voisins dans l'ordre de l'annuaire (numéro +-1) : erreurs de
#        Mistral en limite de page ; le département de la ligne est alors CORRIGÉ ;
#   D2 = le reste de la France ; le département de la ligne n'est PAS corrigé.
# La valeur de methode_commune donne la règle et le niveau (ex. « 3_exact_D1 »).
#  1_exact_D0    : même nom dans D0 ;
#  2_debut_D0    : la commune de D0 COMMENCE par le nom (« aix » -> Aix-en-Provence,
#                  « puy » -> Le Puy-en-Velay) ; chef-lieu le plus élevé ;
#  3_exact_D1    : même nom dans D1 (Vitry-le-François lu en Haute-Marne) ;
#  4_debut_D1    : la commune de D1 commence par le nom, chef-lieu de canton au moins,
#                  seule à son rang (« tournon » lu dans les Ardennes -> Tournon-sur-Rhône) ;
#  5_jw005_D0    : Jaro-Winkler <= 0,05 dans D0 (fautes d'OCR) ;
#  6_contient_D0 : le nom CONTIENT le nom entier d'une commune de D0 (« vichy vichyssois »,
#                  « pont eveque honfleur trouville ») ; commune en tête, puis la plus
#                  longue, puis le chef-lieu le plus élevé ;
#  7_gentile_D0  : on retire les mots de fin qui ressemblent à un gentilé (« caladois »)
#                  ou à un ajout (« bains », « thermal ») et on refait 1 et 2 ;
#  8_jw010_D0    : Jaro-Winkler <= 0,10 dans D0, même première lettre, nom d'au moins
#                  6 lettres, 1 lettre d'écart (2 si au moins 10 lettres) ; sinon
#                  Châlons-sur-Marne -> Châtillon-sur-Marne, Péronne -> Penne ;
#  9_exact_D2    : même nom qu'une SEULE commune de France, chef-lieu de canton au moins ;
#  10_manuel     : table manuelle, seulement si rien n'a été trouvé.
# Une « ville » égale au nom de son département n'est cherchée ni en D1 ni en D2.
# Sinon, pas de rattachement : une suggestion est écrite dans la table manuelle.
# Pas de recherche floue en D1 ni au-delà de 0,10 en D0 : surtout des erreurs.
# meme_page = FALSE (ville héritée d'une autre page) : seules les règles
# dans le département de la ligne sont tentées. Si elles échouent, la ville vient
# presque toujours du département précédent : pas de correction de département,
# pas de commune lointaine ; la ligne reste sans commune (methode
# « 0_rejet_autre_page ») et la commune est retrouvée ensuite par le panel
# (com_harmonisee, étape D). Sans cette règle, la plupart des lignes rattachées en D1
# depuis une ville héritée d'une autre page finissent en journal d'une seule édition.
match_town <- function(nom, dep, meme_page = TRUE) {
  none = list(com = NA_character_, methode = NA_character_, distance = NA_real_,
              n_ex_aequo = NA_integer_, suggestion = NA_character_)
  if (is.na(nom)) return(none)
  nom = str_squish(str_replace_all(paste0(" ", nom, " "), " et ", " "))
  key = paste0(dep, "|", nom)
  if (key %in% rejets_communes) return(none)
  if (nom %in% hors_france_noms) { none$methode = "0_hors_france"; return(none) }
  if (key %in% names(anciens_noms)) nom = unname(anciens_noms[key])
  cand = communes[communes$dep_insee %in% cand_deps(dep), ]
  if (nrow(cand) == 0) return(none)
  d = stringdist::stringdist(nom, cand$nom, method = "jw")
  take = function(rows, methode, ord) {
    c2 = cand[rows, , drop = FALSE]; o = do.call(order, ord(c2)); c2 = c2[o, , drop = FALSE]
    top = ord(c2[1, , drop = FALSE]); same = rep(TRUE, nrow(c2))
    for (k in seq_along(top)) same = same & ord(c2)[[k]] == top[[k]]
    list(com = c2$com[1], methode = methode, distance = d[rows][o][1],
         n_ex_aequo = sum(same), suggestion = NA_character_)
  }
  by_dist = function(c2) list(stringdist::stringdist(nom, c2$nom, method = "jw"), -c2$chef_lieu)
  exact_or_start = function(x) {
    hit = which(cand$nom == x)
    if (length(hit)) return(list(hit = hit, how = "exact"))
    if (nchar(x) >= 3) {
      hit = which(startsWith(cand$nom, paste0(x, " ")))
      if (length(hit)) return(list(hit = hit, how = "debut"))
    }
    NULL
  }
  r = exact_or_start(nom)
  if (!is.null(r) && r$how == "exact") return(take(r$hit, "1_exact_D0", function(c2) list(-c2$chef_lieu)))
  if (!is.null(r)) return(take(r$hit, "2_debut_D0", function(c2) list(-c2$chef_lieu, nchar(c2$nom))))
  # erreur de département de Mistral : le plus souvent le département voisin dans
  # l'ordre de l'annuaire (numéro +-1 : Quimperlé lu dans le Gard 30 au lieu du
  # Finistère 29, Vitry-le-François lu en Haute-Marne 52 au lieu de la Marne 51).
  # Nom EXACT seulement (le flou dans les départements voisins donnait surtout des
  # erreurs). Le département de la ligne est alors corrigé.
  # Une « ville » égale au nom du département de la ligne n'est pas cherchée ailleurs.
  # Puis, dans les départements voisins : la commune commençant par le nom est aussi
  # acceptée si elle est au moins chef-lieu de canton et seule à ce rang
  # (« tournon » lu dans les Ardennes 8 -> Tournon-sur-Rhône, Ardèche 7).
  nom_dep = key %in% dep_noms
  dn = suppressWarnings(as.numeric(dep))
  vois = setdiff(unlist(lapply(as.character(c(dn - 1, dn + 1)), cand_deps)), cand_deps(dep))
  hv = if (nom_dep || !meme_page) integer(0) else which(communes$nom == nom & communes$dep_insee %in% vois)
  if (length(hv)) {
    a = communes[hv, ][order(-communes$chef_lieu[hv]), ][1, ]
    return(list(com = a$com, methode = "3_exact_D1", distance = 0,
                n_ex_aequo = length(hv), suggestion = NA_character_))
  }
  hv = if (nom_dep || !meme_page || nchar(nom) < 3) integer(0) else
    which(startsWith(communes$nom, paste0(nom, " ")) & communes$dep_insee %in% vois & communes$chef_lieu >= 1)
  if (length(hv) && sum(communes$chef_lieu[hv] == max(communes$chef_lieu[hv])) == 1) {
    a = communes[hv[which.max(communes$chef_lieu[hv])], ]
    return(list(com = a$com, methode = "4_debut_D1", distance = NA_real_,
                n_ex_aequo = 1L, suggestion = NA_character_))
  }
  hit = which(d <= 0.05)
  if (length(hit)) return(take(hit, "5_jw005_D0", by_dist))
  ok = !is.na(cand$nom) & nchar(cand$nom) >= 4
  hit = which(ok & str_detect(paste0(" ", nom, " "), fixed(paste0(" ", cand$nom, " "))))
  if (length(hit)) return(take(hit, "6_contient_D0", function(c2)
    list(-as.integer(startsWith(nom, c2$nom)), -nchar(c2$nom), -c2$chef_lieu)))
  # raccourci : seulement en retirant des mots de fin qui ressemblent à un gentilé
  # (-ais, -ois, -iens, -ins...) ou à un ajout (bains, thermal), puis un « st » orphelin
  w = str_split(nom, " ")[[1]]
  extra_rx = "^(.{3,}(ais|ois|iens|ens|ins|ains|ans|ats|aises|oises)|bains|thermal|ville|petit)$"
  k = length(w)
  while (k > 1 && str_detect(w[k], extra_rx)) k = k - 1
  while (k > 1 && w[k] == "st") k = k - 1
  if (k < length(w)) {
    x = paste(w[1:k], collapse = " ")
    r = if (nchar(x) >= 3) exact_or_start(x) else NULL
    if (!is.null(r)) return(take(r$hit, "7_gentile_D0", function(c2) list(-c2$chef_lieu, nchar(c2$nom))))
  }
  # jw_0.10 : même première lettre, nom d'au moins 6 lettres, 1 lettre de différence
  # (2 si le nom a au moins 10 lettres)
  lev = stringdist::stringdist(nom, cand$nom, method = "osa")
  hit = which(d <= 0.10 & substr(cand$nom, 1, 1) == substr(nom, 1, 1) & nchar(nom) >= 6 &
                (lev <= 1 | (lev <= 2 & nchar(nom) >= 10)))
  if (length(hit)) return(take(hit, "8_jw010_D0", by_dist))
  # commune d'un département plus lointain : nom EXACT d'une seule commune en
  # France, au moins chef-lieu de canton (Florac lu dans l'Aude 11, Florac est en Lozère
  # 48). Ici le département de la ligne n'est PAS corrigé : ce n'est pas toujours une
  # erreur (journal d'un département imprimé dans une grande ville voisine, Metz annexée
  # rangée en Meurthe-et-Moselle...). À vérifier dans le fichier des rattachements.
  ailleurs = which(communes$nom == nom & !(communes$dep_insee %in% cand_deps(dep)))
  if (!nom_dep && meme_page && length(ailleurs) == 1 && communes$chef_lieu[ailleurs] >= 1)
    return(list(com = communes$com[ailleurs], methode = "9_exact_D2", distance = 0,
                n_ex_aequo = 1L, suggestion = NA_character_))
  # ville héritée d'une autre page, introuvable dans son département : pas de
  # rattachement hors département ; la commune viendra du panel (com_harmonisee)
  if (!meme_page) none$methode = "0_rejet_autre_page"
  # pas de rattachement : suggestion pour la table manuelle
  if (length(ailleurs)) {
    a = communes[ailleurs, ][order(-communes$chef_lieu[ailleurs]), ][1, ]
    none$suggestion = paste0(a$ville, " (", a$com, ", autre département)")
  } else {
    b = which.min(d)
    if (length(b) && d[b] <= 0.2) {
      none$suggestion = paste0(cand$ville[b], " (", cand$com[b], ")")
      none$distance = d[b]
    }
  }
  none
}

towns = clean_df %>%
  filter(!is.na(ville), as.numeric(dep_num) <= 90) %>%
  distinct(ville_annuaire = ville, dep_num, ville_meme_page) %>%
  mutate(dep_num = as.character(dep_num),
         nom = clean_ville(ville_annuaire),
         nom = ifelse(nom == "bourg" & dep_num == "1", "bourg en bresse", nom))
res = Map(match_town, towns$nom, towns$dep_num, towns$ville_meme_page)
towns = towns %>%
  mutate(com = vapply(res, `[[`, "", "com"),
         methode_commune = vapply(res, `[[`, "", "methode"),
         distance = vapply(res, `[[`, 0, "distance"),
         n_ex_aequo = vapply(res, `[[`, 0L, "n_ex_aequo"),
         suggestion = vapply(res, `[[`, "", "suggestion"))

# TABLE MANUELLE, jointe sur la ville et le département.
# Lue dans lookup_tables/missing_communes_map.csv (jamais modifié) et, si elle existe, dans la
# copie lookup_tables/missing_communes_map_completed.csv que l'on complète à la main (prioritaire).
# Le rattachement automatique passe EN PREMIER ; la table manuelle ne sert que pour les
# villes que les règles n'ont pas rattachées.
map_path = paste0(wd_path, "/1_data_preparation/lookup_tables/missing_communes_map.csv")
map_path_mx = paste0(wd_path, "/1_data_preparation/lookup_tables/missing_communes_map_completed.csv")
read_map <- function(p) {
  if (!file.exists(p)) return(NULL)
  read.csv(p, colClasses = "character", fileEncoding = "UTF-8") %>%
    mutate(dep_num = as.character(as.numeric(dep_num)),
           com = ifelse(is.na(com) | com %in% c("", "NA"), NA, str_pad(com, 5, pad = "0")))
}
hand_all = bind_rows(read_map(map_path_mx), read_map(map_path))
hand = hand_all %>% filter(!is.na(com)) %>% distinct(ville_annuaire, dep_num, .keep_all = TRUE) %>%
  select(ville_annuaire, dep_num, com_main = com)
towns = towns %>%
  left_join(hand, by = c("ville_annuaire", "dep_num")) %>%
  mutate(methode_commune = ifelse(is.na(com) & !is.na(com_main) & com_main %in% communes$com,
                                  "10_manuel", methode_commune),
         com = ifelse(methode_commune %in% "10_manuel", com_main, com)) %>%
  select(-com_main)

# table à compléter à la main : toutes les lignes déjà saisies (jamais retirées) +
# les villes encore sans commune, avec une suggestion à jour. Les lignes vides d'un run
# précédent dont la ville est maintenant rattachée automatiquement ne sont pas reprises.
# Écrite dans missing_communes_map_completed.csv seulement ; missing_communes_map.csv ne change pas.
a_remplir = towns %>%
  filter(is.na(com), ville_meme_page, !(methode_commune %in% "0_hors_france")) %>%
  transmute(ville_annuaire, dep_num, com = NA_character_, suggestion, distance = round(distance, 3))
write.csv(bind_rows(hand_all %>% filter(!is.na(com)) %>%
                      select(any_of(c("ville_annuaire", "dep_num", "com", "suggestion", "distance"))) %>%
                      mutate(across(any_of("distance"), ~ suppressWarnings(as.numeric(.)))),
                    a_remplir) %>%
            distinct(ville_annuaire, dep_num, .keep_all = TRUE) %>%   # une saisie manuelle prime
            arrange(ville_annuaire, dep_num),
          map_path_mx, row.names = FALSE, na = "")

# rattachements à vérifier : jw 0,05-0,10, gentilé retiré, autre département, ou ex aequo
write.csv(towns %>% filter(methode_commune %in% c("8_jw010_D0", "7_gentile_D0", "3_exact_D1", "4_debut_D1", "9_exact_D2") | n_ex_aequo > 1) %>%
            left_join(communes %>% select(com, ville_insee = ville), by = "com"),
          paste0(wd_path, "/data/2_temp_data/fnd_communes_a_verifier.csv"), row.names = FALSE)

commune_match_db = towns %>%
  left_join(communes %>% select(com, ville, arrondissement, dep_insee), by = "com") %>%
  # département corrigé quand la commune a été trouvée dans un autre département
  mutate(dep_corrige = ifelse(methode_commune %in% c("3_exact_D1", "4_debut_D1"),
                              dep_insee, NA_character_)) %>%
  select(ville_annuaire, dep_num, ville_meme_page, ville, com, arrondissement, methode_commune, dep_corrige)
message("[C] villes sans commune : ", sum(is.na(commune_match_db$com)), " / ", nrow(commune_match_db),
        " (dont rejetées, ville d'une autre page : ", sum(commune_match_db$methode_commune %in% "0_rejet_autre_page"), ")")

clean_df = clean_df %>%
  rename(ville_annuaire = ville) %>%
  mutate(dep_num = as.character(dep_num)) %>%
  left_join(commune_match_db, by = c("ville_annuaire", "dep_num", "ville_meme_page"),
            relationship = "many-to-one", na_matches = "never") %>%
  # la ligne prend le département de sa commune quand Mistral s'était trompé
  mutate(dep_num = ifelse(!is.na(dep_corrige), dep_corrige, dep_num)) %>%
  select(-dep_corrige)

## IDENTIFYING ACCROSS-YEARS NEWSPAPERS #####

# Méthode : on construit des « chaînes » (un journal) édition après édition.
#  doublons dans une édition : même année, même département, même titre, même
#       commune -> on garde la ligne la plus complète, les autres sont exportées ;
#  candidats : une chaîne ouverte et une ligne de l'édition suivante sont comparées
#       seulement si elles ont EXACTEMENT le même département, et la même commune quand
#       les deux en ont une (une commune manquante est acceptée, avec un seuil plus
#       strict ; une commune différente seulement pour un titre identique) ;
#  score = distance de Jaro-Winkler entre le titre de la ligne et les deux derniers
#       titres de la chaîne (le plus petit), « saint » -> « st », espaces ignorés ; un
#       titre contenu en entier dans l'autre (« républicain orléanais » / « républicain
#       orléanais et du centre ») compte comme 0,05 ; un score flou exige au plus 2-3
#       lettres de différence ;
#  fenêtre en ÉDITIONS (il manque 1899, 1902, 1904, 1906) : titre quasi identique
#       (score <= 0,05) jusqu'à 6 éditions d'écart, titre plus éloigné (<= 0,10)
#       jusqu'à 2 éditions ; commune manquante : score <= 0,05 et 3 éditions au plus ;
#  une ligne par journal et par édition : les paires sont prises du meilleur score
#       au moins bon (puis l'écart le plus court), chaque chaîne et chaque ligne ne
#       servent qu'une fois. Deux journaux présents la même année ne peuvent donc pas
#       fusionner, et le résultat ne dépend d'aucun ordre arbitraire.
d_seuil_exact = 0.05; d_seuil_flou = 0.10
d_gap_exact = 6; d_gap_flou = 2; d_gap_sans_com = 3

# doublons dans une édition
clean_df = clean_df %>%
  mutate(.nonvide = rowSums(!is.na(across(everything())))) %>%
  group_by(year, dep_num, titre, com) %>%
  mutate(.rang = rank(-.nonvide, ties.method = "first"), .n = n()) %>%
  ungroup()
write.csv(clean_df %>% filter(.n > 1) %>% arrange(year, dep_num, titre, .rang) %>%
            select(annuaire_id_yn, year, dep_num, com, titre_brut, titre, ville, .rang),
          paste0(wd_path, "/data/2_temp_data/fnd_doublons.csv"), row.names = FALSE)
message("[D1] doublons supprimés : ", sum(clean_df$.rang > 1))
clean_df = clean_df %>% filter(.rang == 1) %>% select(-.nonvide, -.rang, -.n)

# score titre. Les titres sont comparés après « saint(e) » -> « st » et SANS les espaces
# (l'OCR coupe des mots : « e cole supe rieure »). Score = Jaro-Winkler ; un titre d'au
# moins 2 mots contenu en entier dans l'autre compte 0,05. Un score flou (> 0) n'est
# gardé que s'il y a au plus 2 lettres de différence (3 pour un titre d'au moins 24
# lettres) : sinon « écho du sud-ouest » / « croix du sud-ouest », « annales de la
# société d'horticulture » / « d'agriculture » seraient liés.
title_key <- function(x) str_replace_all(x, "\\bsainte?\\b", "st")
title_score <- function(a, b) {
  a = title_key(a); b = title_key(b)
  na_ = str_remove_all(a, " "); nb_ = str_remove_all(b, " ")
  lev = stringdist::stringdist(na_, nb_, method = "osa")
  # Jaro-Winkler pénalise fortement une lettre insérée au milieu d'un long titre
  # (« nouvellesliste de montivilliers... » / « nouvelliste... » : 0,136) ; on prend
  # le plus petit de Jaro-Winkler et de Levenshtein rapporté à la longueur (3/48 = 0,06).
  # La limite de 2-3 lettres d'écart (lev_max ci-dessous) reste exigée.
  s = pmin(stringdist::stringdist(na_, nb_, method = "jw"), lev / pmax(nchar(na_), nchar(nb_), 1))
  wa = str_count(a, " ") >= 1; wb = str_count(b, " ") >= 1
  # inclusion acceptée seulement si le titre court est le DÉBUT du long
  # (« républicain orléanais » / « ... et du centre »), ou s'il n'y a que 1-2 mots en
  # plus (« petit épicier français »), ou si le long annonce une fusion (« réunis »).
  # Sinon un nom de lieu seul reliait des journaux différents : « haute marne » /
  # « almanach agricole de haute marne » / « bulletin de société artistique de haute
  # marne » ; « sud ouest » / « petit radical du sud ouest ».
  na_w = str_count(a, " ") + 1; nb_w = str_count(b, " ") + 1
  inc_ok = function(s, l, ns, nl) startsWith(l, paste0(s, " ")) | (nl - ns <= 2) | str_detect(l, "\\breunis\\b")
  inc = (wa & str_detect(paste0(" ", b, " "), fixed(paste0(" ", a, " "))) & inc_ok(a, b, na_w, nb_w)) |
        (wb & str_detect(paste0(" ", a, " "), fixed(paste0(" ", b, " "))) & inc_ok(b, a, nb_w, na_w))
  inc[is.na(inc)] = FALSE
  lev_max = ifelse(pmax(nchar(na_), nchar(nb_)) >= 24, 3, 2)
  ifelse(s == 0, 0, ifelse(inc, pmin(s, 0.05), ifelse(lev <= lev_max, s, Inf)))
}

build_chains <- function(d) {
  d = d %>% mutate(.row = row_number(), .y = as.numeric(year))
  eds = sort(unique(d$.y))
  d$.e = match(d$.y, eds)
  chain = rep(NA_integer_, nrow(d)); link_score = rep(NA_real_, nrow(d)); link_gap = rep(NA_integer_, nrow(d))
  link_comdiff = rep(NA, nrow(d))
  # état des chaînes ouvertes
  # coms = toutes les communes déjà vues dans la chaîne (« |c1|c2| ») : une ligne
  # est de la « même commune » si sa commune en fait partie. Avant, seule la commune de
  # la dernière édition comptait : une seule erreur de ville cassait le journal (Le
  # Lovérien lu à Elbeuf en 1906 : les éditions 1907-1913, à Louviers, devenaient un
  # autre journal). Le département doit toujours être exactement le même.
  ch = tibble(cid = integer(0), dep = character(0), coms = character(0), last_e = integer(0),
              t1 = character(0), t2 = character(0))
  next_id = 1L
  for (e in seq_along(eds)) {
    r = d %>% filter(.e == e) %>% select(.row, dep = dep_num, com_r = com, titre)
    open = ch %>% filter(e - last_e <= d_gap_exact)
    pairs = r %>% filter(!is.na(titre), !is.na(dep)) %>%
      inner_join(open, by = "dep", relationship = "many-to-many")
    if (nrow(pairs)) {
      pairs = pairs %>%
        mutate(gap = e - last_e,
               com_both = !is.na(com_r) & coms != "|",
               com_diff = com_both & !(str_detect(coms, fixed(paste0("|", com_r, "|"))) %in% TRUE),
               s1 = title_score(titre, t1),
               s2 = ifelse(is.na(t2), Inf, title_score(titre, t2)),
               score = pmin(s1, s2)) %>%
        filter((com_both & !com_diff & ((score <= d_seuil_exact & gap <= d_gap_exact) |
                                        (score <= d_seuil_flou & gap <= d_gap_flou))) |
               (!com_both & score <= d_seuil_exact & gap <= d_gap_sans_com) |
               # commune différente (souvent une erreur de ville de Mistral : « Gazette
               # corse » à Ajaccio puis Bastia) : seulement le MÊME titre, 2 éditions au plus
               (com_diff & score == 0 & gap <= d_gap_flou)) %>%
        # même commune d'abord, puis meilleur score, puis écart le plus court
        arrange(com_diff, score, gap, cid, .row)
      # appariement glouton un-pour-un
      used_c = integer(0); used_r = integer(0)
      keep = logical(nrow(pairs))
      for (k in seq_len(nrow(pairs))) {
        if (pairs$cid[k] %in% used_c || pairs$.row[k] %in% used_r) next
        keep[k] = TRUE; used_c = c(used_c, pairs$cid[k]); used_r = c(used_r, pairs$.row[k])
      }
      pairs = pairs[keep, ]
      chain[pairs$.row] = pairs$cid; link_score[pairs$.row] = pairs$score; link_gap[pairs$.row] = pairs$gap
      link_comdiff[pairs$.row] = pairs$com_diff
      # mise à jour des chaînes prolongées
      upd = pairs %>% select(cid, .row, titre, com_r)
      ch = ch %>% left_join(upd, by = "cid") %>%
        mutate(t2 = ifelse(!is.na(.row) & titre != t1, t1, t2),
               t1 = ifelse(!is.na(.row), titre, t1),
               coms = ifelse(!is.na(.row) & !is.na(com_r) &
                               !(str_detect(coms, fixed(paste0("|", com_r, "|"))) %in% TRUE),
                             paste0(coms, com_r, "|"), coms),
               last_e = ifelse(!is.na(.row), e, last_e)) %>%
        select(-.row, -titre, -com_r)
    }
    # lignes non rattachées : nouvelles chaînes
    new = r %>% filter(is.na(chain[.row]))
    if (nrow(new)) {
      ids = next_id - 1L + seq_len(nrow(new)); next_id = next_id + nrow(new)
      chain[new$.row] = ids
      ch = bind_rows(ch, tibble(cid = ids, dep = new$dep,
                                coms = ifelse(is.na(new$com_r), "|", paste0("|", new$com_r, "|")), last_e = e,
                                t1 = new$titre, t2 = NA_character_))
    }
  }
  tibble(.row = seq_len(nrow(d)), chain = chain, link_score = link_score, link_gap = link_gap,
         link_comdiff = link_comdiff)
}

clean_df = clean_df %>% mutate(dep_num = as.character(dep_num), com = as.character(com))
links = build_chains(clean_df)
clean_df = clean_df %>%
  mutate(clean_titre = clean_title(titre),
         temp_id = as.character(links$chain),
         lien_score = round(links$link_score, 3),
         lien_ecart_editions = links$link_gap,
         lien_commune_differente = links$link_comdiff) %>%
  group_by(temp_id) %>%
  # la ville n'est complétée que si le journal n'a qu'une seule ville
  mutate(ville = if (n_distinct(na.omit(ville)) == 1) first(na.omit(ville)) else ville,
         annuaire_id = temp_id,
         # commune principale du journal (la plus fréquente), sans écraser la
         # commune de chaque année
         com_principale = { t = table(com); if (length(t)) names(t)[which.max(t)] else NA_character_ },
         ville_principale = ville[match(com_principale, com)]) %>%
  ungroup()

# COMMUNE HARMONISÉE (com reste la commune lue chaque année). Un journal peut
# changer de commune (dans son département : une chaîne ne quitte jamais son
# département) ; un vrai déménagement dure plusieurs éditions (A A B B). Une commune
# présente UNE seule édition entre deux éditions identiques (A B A) est presque
# toujours une ville mal héritée (« Miramas-gare » donné à des journaux de Marseille) :
# elle prend la commune de ses voisines, sauf si sa ville est écrite sur la ligne et
# que les voisines ne le sont pas. Une commune manquante prend celle des éditions
# voisines si elles sont d'accord, ou de la seule voisine connue en début ou fin de
# journal. com_harmonisee_modif = TRUE quand la valeur diffère de com.
clean_df = clean_df %>%
  mutate(.ord = row_number(), .y = as.numeric(year)) %>%
  arrange(annuaire_id, .y) %>%
  group_by(annuaire_id) %>%
  mutate(.pc = zoo::na.locf(lag(com), na.rm = FALSE),
         .nc = zoo::na.locf(lead(com), fromLast = TRUE, na.rm = FALSE),
         com_harmonisee = case_when(
           # une ville ÉCRITE sur la ligne n'est remplacée que si les deux voisines sont
           # aussi écrites (sinon « Apt » écrit en 1889 était remplacé par l'Avignon
           # hérité d'une autre page en 1888 et 1890)
           !is.na(com) & !is.na(lag(com)) & !is.na(lead(com)) & lag(com) == lead(com) & com != lag(com) &
             (ville_source != "ecrite" | (lag(ville_source) == "ecrite" & lead(ville_source) == "ecrite")) ~ lag(com),
           is.na(com) & !is.na(.pc) & !is.na(.nc) & .pc == .nc ~ .pc,
           is.na(com) & !is.na(.pc) & is.na(.nc) ~ .pc,
           is.na(com) & is.na(.pc) & !is.na(.nc) ~ .nc,
           TRUE ~ com)) %>%
  ungroup() %>%
  mutate(com_harmonisee_modif = (is.na(com) != is.na(com_harmonisee)) |
           (!is.na(com) & !is.na(com_harmonisee) & com != com_harmonisee),
         ville_harmonisee = communes$ville[match(com_harmonisee, communes$com)]) %>%
  arrange(.ord) %>%
  select(-.ord, -.y, -.pc, -.nc)
message("[D9] communes harmonisées : ", sum(clean_df$com_harmonisee_modif),
        " (dont commune manquante complétée : ", sum(is.na(clean_df$com) & !is.na(clean_df$com_harmonisee)), ")")

# JOURNAUX HORS DE FRANCE (Monaco). Beaucoup de lignes « Monte-Carlo » sont des
# journaux de Nice qui ont hérité de la ville par SUPRA (Journal de Nice, Petit Niçois) :
# pour eux la commune harmonisée (Nice) est juste. Un journal est hors de France s'il a au
# moins une ville hors de France ÉCRITE sur la ligne et aucune ville française écrite
# (Journal de Monaco, Écho de Monte-Carlo) : toutes ses lignes perdent alors la commune
# harmonisée (sinon Menton ou Nice venaient des éditions voisines).
clean_df = clean_df %>%
  group_by(annuaire_id) %>%
  mutate(hors_france = any(methode_commune %in% "0_hors_france" & ville_source == "ecrite") &
           !any(!is.na(com) & ville_source == "ecrite")) %>%
  ungroup() %>%
  mutate(ville = ifelse(hors_france & is.na(com), NA_character_, ville),   # ville recopiée en D6
         com_harmonisee = ifelse(hors_france, NA_character_, com_harmonisee),
         ville_harmonisee = ifelse(hors_france, NA_character_, ville_harmonisee),
         com_harmonisee_modif = (is.na(com) != is.na(com_harmonisee)) |
           (!is.na(com) & !is.na(com_harmonisee) & com != com_harmonisee))
message("[C8] journaux hors de France : ", n_distinct(clean_df$annuaire_id[clean_df$hors_france]),
        " (", sum(clean_df$hors_france), " lignes)")

# TIRAGE QUI EST L'ANNÉE DE FONDATION (décalage de colonnes non vu au recalage) : si le
# tirage est une année (1600-1914), que la fondation de la ligne est vide et que cette
# année est la fondation du même journal lue une autre édition, la valeur passe dans
# fondation et le tirage devient NA (recalage_tirage = TRUE).
fond_journal = clean_df %>% filter(!is.na(fondation)) %>% distinct(annuaire_id, .f = fondation) %>%
  mutate(.hit = TRUE)
clean_df = clean_df %>%
  left_join(fond_journal, by = c("annuaire_id", "tirage" = ".f")) %>%
  mutate(recalage_tirage = (.hit %in% TRUE) & is.na(fondation) & tirage >= 1600 & tirage <= 1914,
         recalage_tirage = recalage_tirage %in% TRUE,
         fondation = ifelse(recalage_tirage, tirage, fondation),
         tirage = ifelse(recalage_tirage, NA, tirage)) %>%
  select(-.hit)
message("[D10] tirages déplacés vers fondation : ", sum(clean_df$recalage_tirage))

# table intermédiaire et liens à contrôler : titres différents ou
# écart de plus d'une édition
write.csv(clean_df %>% select(titre, annuaire_id_yn, year, com, dep_num, clean_titre, temp_id),
          paste0(wd_path, "/data/2_temp_data/fnd_cross_filled_db.csv"), row.names = FALSE)
write.csv(clean_df %>% group_by(annuaire_id) %>%
            filter(any(lien_score > 0 | lien_commune_differente, na.rm = TRUE)) %>%
            ungroup() %>% arrange(as.numeric(annuaire_id), as.numeric(year)) %>%
            select(annuaire_id, year, dep_num, ville, com, titre_brut, titre, lien_score,
                   lien_ecart_editions, lien_commune_differente),
          paste0(wd_path, "/data/2_temp_data/fnd_liens_a_verifier.csv"), row.names = FALSE)
message("[D] journaux : ", n_distinct(clean_df$annuaire_id), " pour ", nrow(clean_df), " lignes")

## VARIABLES CLEANUP #####

# Les prix et le tirage sont convertis en nombres à l'étape B ; fondation aussi.

### Periodicity #####

# periodnum = nombre de jours entre deux numéros (1 quotidien, 7 hebdomadaire...).
# Règles de lecture : nombres en chiffres ou en lettres (« 6 fois par
# semaine », « six fois par an », « 4 ou 5 fois par an » -> moyenne), « tous les deux
# mois », abréviations (« heb », « biheb », « triheb », « tribehd »...). Les mots
# « bi- », « tri- », « semi- » doivent être en début de mot (« publié ... hebdomadaire »
# n'est pas bihebdomadaire). « Irrégulier » reste NA.
get_period <- function(x) {
  x = tolower(x)
  x = str_replace_all(x, c("\\bune?\\b" = "1", "\\bdeux\\b" = "2", "\\btrois\\b" = "3",
                           "\\bquatre\\b" = "4", "\\bcinq\\b" = "5", "\\bsix\\b" = "6",
                           "\\bsept\\b" = "7", "\\bhuit\\b" = "8", "\\bdix\\b" = "10",
                           "\\bdouze\\b" = "12", "\\bquinze\\b" = "15"))
  # « n fois / numéros / fascicules / livraisons par semaine, mois, an », « 6/an »
  par_unite = function(unit_rx, days) {
    m = str_match(x, paste0("(\\d+)(?:\\s*(?:ou|a|-)\\s*(\\d+))?\\s*",
                            "(?:(?:fois|numeros?|nos|n os|fascicules?|livraisons?)\\s*)?par\\s*", unit_rx))
    m2 = str_match(x, paste0("(\\d+)\\s*/\\s*", unit_rx, "\\b"))
    m[is.na(m[, 2]), 2] = m2[is.na(m[, 2]), 2]
    n = ifelse(is.na(m[, 3]), as.numeric(m[, 2]), (as.numeric(m[, 2]) + as.numeric(m[, 3])) / 2)
    days / n
  }
  tous_les = function(unit_rx, days) {
    m = str_match(x, paste0("tous\\s*les\\s*(\\d+)\\s*", unit_rx))
    days * as.numeric(m[, 2])
  }
  p_sem = par_unite("sem", 7); p_mois = par_unite("mois", 30.5); p_an = par_unite("an", 365)
  t_j = tous_les("jours?", 1); t_m = tous_les("mois", 30.5); t_a = tous_les("ans?", 365)
  # bi-/tri-hebdomadaire, y compris les fautes d'OCR d'une lettre (« bilhebd »,
  # « triehebd », « bihcd »)
  heb = "(hebd|heb|hbd|hcd|hed|ehd|hd)"
  case_when(
    !is.na(p_sem) ~ p_sem,
    !is.na(p_mois) ~ p_mois,
    !is.na(p_an) ~ p_an,
    str_detect(x, "quinzaine") ~ 15,
    str_detect(x, "quot") ~ 1,
    str_detect(x, paste0("\\b(bi|semi)[a-z]?[- ]?", heb)) ~ 7 / 2,
    str_detect(x, paste0("\\btri[a-z]?[- ]?b?", heb)) ~ 7 / 3,
    str_detect(x, "hebd|\\bheb|\\bhbd|\\bsem\\b") ~ 7,
    str_detect(x, "\\b(bi|semi)[- ]?mens") ~ 30.5 / 2,
    str_detect(x, "\\btri[- ]?mens") ~ 30.5 / 3,
    str_detect(x, "\\bbi[- ]?mest") ~ 30.5 * 2,
    str_detect(x, "\\btrim") ~ 30.5 * 3,
    str_detect(x, "semest") ~ 365 / 2,
    str_detect(x, "mens") ~ 30.5,
    str_detect(x, "annu") ~ 365,
    # « tous les deux mois » en dernier : « hebd., avec supplément tous les deux mois »
    # est hebdomadaire
    !is.na(t_j) ~ t_j,
    !is.na(t_m) ~ t_m,
    !is.na(t_a) ~ t_a,
    TRUE ~ NA_real_
  )
}

clean_df = clean_df %>%
  mutate(.ord = row_number(),
         periodnum = get_period(periodicite)) %>%
  # interpolation par journal : une édition sans périodicité, ENTRE deux éditions
  # du même journal qui ont la MÊME périodicité (quel que soit le nombre d'éditions
  # manquantes), prend cette valeur ; periodnum_interpole = TRUE. Pas d'interpolation
  # entre deux valeurs différentes, ni avec une valeur d'un seul côté.
  arrange(annuaire_id, as.numeric(year)) %>%
  group_by(annuaire_id) %>%
  mutate(.prev = zoo::na.locf(periodnum, na.rm = FALSE),
         .next = zoo::na.locf(periodnum, fromLast = TRUE, na.rm = FALSE),
         periodnum_interpole = is.na(periodnum) & !is.na(.prev) & !is.na(.next) & .prev == .next,
         periodnum = ifelse(periodnum_interpole, .prev, periodnum)) %>%
  ungroup() %>%
  arrange(.ord) %>%
  select(-.ord, -.prev, -.next)
message("[E2] périodicités interpolées : ", sum(clean_df$periodnum_interpole))

### Politics #####

# Recherche EXACTE en début de mot, sur le texte normalisé (clean_title), sans tolérance
# de faute (sinon « anarch » est trouvé dans « monarch », « peche » dans « dépêche »).
# Un motif précédé de « anti » ou « contre » (« anti républicain ») ne compte pas.
# Orientation politique : lue d'abord dans la colonne orientation_pol ; le titre, la
# description et la spécialité ne servent que si l'orientation est vide (sinon
# « ancien organe bonapartiste » dans la description rendrait monarchiste un journal
# d'orientation « républicain »). Les spécialités (_spe) sont lues dans tout le texte.
# Un motif qui n'apparaît que dans le nom de la ville du journal ne compte pas.

# « anticlérical » et « rallié » (ralliés à la République : républicain ET
# conservateur). « rallié(e)(s) » en mot entier : « ralliement » (« Le Ralliement », « journal
# de ralliement des huissiers ») n'est pas politique.
rallie_pattern = "rallie(e|s|es)?( |$)"
republican_patterns_pol <- c("republi", "democrat", "opportunist", "radical", "progress", "gauche",
                             "anti ?cleric", rallie_pattern)
# « centre » seul est le plus souvent géographique dans un titre ou une description
# (« Journal du Centre », « Affiches du Centre » : plus de 300 lignes) : il n'est lu que
# dans orientation_pol (voir groups_pol_ori) ; « centre gauche » / « centre droit »
# (groupes parlementaires) restent lus partout.
# « centre droit » -> conservateur seulement (monarchistes orléanistes des années
# 1870) ; « neutre », « incolore », « indépendant » : statut neutral (plus bas)
centrist_patterns_pol <- c("opportunist", "modere", "centre gauche", "libera",
                           "progress")     # aussi républicain
socialist_patterns_pol <- c("socialis", "anarch",
                            "collectivis", "libertaire", "parti ouvrier")
# « conservat(eu|ri|is) » (et non « conserv » : « conservation », « conserves ») ;
# « royalis » (et non « royal » : « Palais-Royal », « Association royale ») ;
# « orleano » : « orléano-bonapartiste ». « Orléans », la ville, et « orléanais » ne
# correspondent à aucun motif. « action fr » : orléaniste et non légitimiste
# (l'Action française soutenait le prétendant d'Orléans)
conservative_patterns_pol <- c(
  "bonapart", "imperi", "napoleon", "legitim", "orleanist", "orleano", "monarch", "cleric",
  "ultramont", "conservat(eu|ri|is)", "react", "droite", "anti repu", "antirepu",
  "action fr", "royalis", "contre rev", "plebiscit", "appel au peuple", "centre droit",
  "constitutionn", rallie_pattern)
monarchist_patterns_pol <- c(
  "bonapart", "imperi", "napoleon", "legitim", "orleanist", "orleano", "monarch",
  "anti repu", "antirepu", "action fr", "royalis", "contre rev", "plebiscit", "appel au peuple")
bonapartist_patterns_pol <- c("bonapart", "imperi", "napoleon", "plebiscit", "appel au peuple")
legitimist_patterns_pol <- c("legitim")
orleanist_patterns_pol <- c("orleanist", "orleano", "action fr")
# « boulangis » (et non « boulang » : « boulangerie ») ; « national », « nation »,
# « patriot » ne sont pas des motifs : ils ne sont presque jamais politiques (« Syndicat
# national agricole », « Union patriotique »)
nationalist_patterns_pol <- c(
  "nationalis", "antisem", "antiju", "anti sem", "anti ju",   # « anti-juif » : le trait d'union devient une espace
  "action fr", "boulangis",
  "revisionnis")   # sur toute la période
# « centre » seul n'est un motif nulle part, même dans l'orientation, où il reste
# géographique (« organe démocratique de la Haute-Vienne et du centre ») : aucun motif
# n'est lu dans orientation_pol seulement
groups_pol_ori = list()
worker_patterns_spe <- c("socialist", "socialism", "travail", "ouvrier", "syndic")
religious_patterns_spe <- c("religi", "chreti", "christ", "catholi", "protestan", "eglis", "ultramont",
                            "ultra mont", "cleric",
                            "benedic", "jesus", "jesui", "congreg", "eclesi", "litur")
agriculture_patterns_spe <- c("agric", "paysan", "horticul", "recolt", "peche", "vinic")
economic_patterns_spe <- c("econom", "annonce", "annuaire", "industri", "financ", "bourse", "commerc",
                           "maritime", "scientifique", "entreprise")
# « la culture » -> « culture »
culture_patterns_spe <- c("littera", "culture", "histoire", "nouvelle", "biblio", "theatr", "feuilleton")

groups_pol = list(republican_pol = republican_patterns_pol, centrist_pol = centrist_patterns_pol,
                  socialist_pol = socialist_patterns_pol, conservative_pol = conservative_patterns_pol,
                  monarchist_pol = monarchist_patterns_pol, bonapartist_pol = bonapartist_patterns_pol,
                  legitimist_pol = legitimist_patterns_pol, orleanist_pol = orleanist_patterns_pol,
                  nationalist_pol = nationalist_patterns_pol)
groups_spe = list(worker_spe = worker_patterns_spe, religious_spe = religious_patterns_spe,
                  agriculture_spe = agriculture_patterns_spe, economic_spe = economic_patterns_spe,
                  culture_spe = culture_patterns_spe)

# un groupe est vrai si l'un de ses motifs est trouvé (en début de mot, sans « anti » /
# « contre » devant) dans le texte, et pas seulement dans le nom de la ville du journal
match_group <- function(text, town, patterns) {
  ut = unique(text); it = match(text, ut)
  uw = unique(town); iw = match(town, uw)
  out = rep(FALSE, length(text))
  for (p in patterns) {
    # « nonx » : marqueur de négation posé dans .txt_pol (« combat … », « ancien … »)
    hit = str_detect(ut, paste0("(^| )", p)) & !str_detect(ut, paste0("(^| )(anti|contre|contr|nonx) ?", p))
    in_town = str_detect(uw, paste0("(^| )", p))
    out = out | ((hit[it] %in% TRUE) & !(in_town[iw] %in% TRUE))
  }
  out
}

clean_df = clean_df %>%
  mutate(.txt_all = clean_title(paste(ifelse(is.na(orientation_pol), "", orientation_pol),
                                      ifelse(is.na(titre), "", titre),
                                      ifelse(is.na(description), "", description),
                                      ifelse(is.na(specialite), "", specialite), sep = " ")),
         .txt_pol = ifelse(!is.na(orientation_pol), clean_title(orientation_pol),
                           clean_title(paste(ifelse(is.na(titre), "", titre),
                                             ifelse(is.na(description), "", description),
                                             ifelse(is.na(specialite), "", specialite), sep = " "))),
         .town = clean_title(paste(ifelse(is.na(ville_annuaire), "", ville_annuaire),
                                   ifelse(is.na(ville), "", ville))),
         # négation élargie, pour les groupes politiques seulement (pas les _spe) :
         # « combat l'ultramontanisme » (clean_title retire « l ») — dans orientation_pol
         # seulement, sinon les titres « Le Combat », « Combat socialiste » seraient niés ;
         # « ancien (organe / journal / parti) napoléonien », sauf « le plus ancien organe … »
         .txt_pol = ifelse(!is.na(orientation_pol),
                           str_replace_all(.txt_pol, "(^| )(combat|combats|combattre|combattant) (contre )?", "\\1nonx "),
                           .txt_pol),
         .txt_pol = str_replace_all(.txt_pol, "(^| )(?<!plus )(ancien|ancienne|anciens|anciennes) (organe |journal |parti )?", "\\1nonx "))
for (g in names(groups_pol)) clean_df[[g]] = match_group(clean_df$.txt_pol, clean_df$.town, groups_pol[[g]])
for (g in names(groups_spe)) clean_df[[g]] = match_group(clean_df$.txt_all, clean_df$.town, groups_spe[[g]])
# motifs ambigus, lus seulement dans la colonne orientation_pol
.ori_txt = ifelse(is.na(clean_df$orientation_pol), "", clean_title(clean_df$orientation_pol))
for (g in names(groups_pol_ori)) clean_df[[g]] = clean_df[[g]] | match_group(.ori_txt, clean_df$.town, groups_pol_ori[[g]])
# « neutre », « incolore », « indépendant » (statut neutral, voir plus bas)
.neutral_txt = match_group(clean_df$.txt_pol, clean_df$.town, c("neutre", "incolore", "independ"))

# Logical operations
# pas républicain si monarchiste
message("[E7] lignes qui ne sont plus républicaines (monarchistes) : ",
        sum(clean_df$republican_pol & clean_df$monarchist_pol))
pol_cols = names(groups_pol)
clean_df = clean_df %>%
  mutate(republican_pol = republican_pol & !monarchist_pol,
         .non_pol = str_detect(.txt_pol, "non pol|pas de politique|sans politique|ni politique|apolitique") %in% TRUE,
         political = republican_pol | centrist_pol | socialist_pol | conservative_pol | monarchist_pol |
           bonapartist_pol | legitimist_pol | orleanist_pol | nationalist_pol,
         # deux statuts exclusifs, écrits seuls dans pol_categories : non_political =
         # « non politique » explicite, même avec un courant ; neutral = « neutre »,
         # « incolore », « indépendant » sans aucun courant et pas non_political
         # (« politique neutre et libérale » reste centriste)
         non_political = .non_pol,
         neutral = !political & !.non_pol & .neutral_txt,
         # sans aucun mot politique : NA ; « non politique » : FALSE (seulement sur les
         # courants : le texte de orientation_pol est gardé)
         across(all_of(pol_cols), ~ ifelse(!political & !non_political & !neutral, NA, .x)),
         political = ifelse(non_political | neutral, FALSE, political)) %>%
  select(-.txt_all, -.txt_pol, -.town, -.non_pol)

# SAVE #####

# départements <= 90 : les colonies, 99, sont retirées ; la Seine, 75, l'est déjà depuis
# l'étape C. Fichier écrit dans fnd_clean.csv, en UTF-8 explicite.
clean_df = clean_df %>%
  filter(as.numeric(dep_num) <= 90, dep_num != "75")

# PÉRIMÈTRE DE LA PLA (voir 1a_pla_cleanup.R), pour comparer les deux bases.
# Département actuel de la commune (com_harmonisee, sinon com ; à défaut dep_num) : la
# Seine-et-Oise 78 couvre aussi 91, 92, 93, 94, 95 ; le Haut-Rhin 68 de 1871-1914 est
# surtout Belfort (90), gardé dans la PLA.
#  dep_hors_pla  = 1 : département exclu de la PLA (inventaire en cours ou pas programmé :
#                  02, 60, 74, 80, 07, 42, 67, 68, 75, 78, 91-95) ;
#  dep_incomplet = 1 : inventaire incomplet dans la PLA (Drôme 26, Deux-Sèvres 79).
# La Moselle (57) et l'outre-mer, exclus de la PLA, ne sont pas dans l'annuaire.
.dep_actuel = substr(coalesce(clean_df$com_harmonisee, clean_df$com), 1, 2)
.dep_actuel = ifelse(is.na(.dep_actuel), str_pad(clean_df$dep_num, 2, pad = "0"), .dep_actuel)
clean_df = clean_df %>%
  mutate(dep_hors_pla = as.numeric(.dep_actuel %in% c("02", "60", "74", "80", "07", "42", "67", "68",
                                                       "75", "78", "91", "92", "93", "94", "95")),
         dep_incomplet = as.numeric(.dep_actuel %in% c("26", "79")))
message("[F2] lignes hors périmètre PLA : ", sum(clean_df$dep_hors_pla),
        " ; inventaire incomplet : ", sum(clean_df$dep_incomplet))

# NOMS EN ANGLAIS (mêmes noms que la PLA quand la variable
# existe dans les deux bases). La commune harmonisée devient la commune du panel :
# com_harmonisee -> com et ville_harmonisee -> mun_com ; la commune avant harmonisation
# reste dans la version de travail sous com_original / mun_com_original.
clean_df = clean_df %>% rename(com_original = com)
names_en = c(newspaper_id = "annuaire_id", newspaper_year_id = "annuaire_id_yn",
             year_edition = "year_annuaire",
             link_score = "lien_score", link_edition_gap = "lien_ecart_editions",
             d_link_other_mun = "lien_commune_differente",
             ocr_file = "file", ocr_row = "file_row_id", ocr_page = "file_page_number", book_page = "Page",
             libelle_annuaire = "ville_annuaire", mun_com_original = "ville", department_code_annuaire = "dep_num",
             arrondissement_code = "arrondissement",
             com_main = "com_principale", town_main = "ville_principale",
             com = "com_harmonisee", mun_com = "ville_harmonisee",
             mun_match_method = "methode_commune", town_source = "ville_source",
             d_town_same_page = "ville_meme_page", d_outside_france = "hors_france",
             d_dept_outside_PLA = "dep_hors_pla", title_link = "clean_titre",   # titre normalisé pour l'appariement entre éditions
             d_frequency_interpolated = "periodnum_interpole", d_circulation_moved = "recalage_tirage",
             d_realigned = "recalage",
             d_com_harmonized_changed = "com_harmonisee_modif", d_dept_incomplete_PLA = "dep_incomplet",
             title_raw = "titre_brut", title_clean = "titre", specialty_raw = "specialite",
             pol_orientation_raw = "orientation_pol", founding_year = "fondation",
             frequency_raw = "periodicite", frequency_days = "periodnum",
             price_subscription1 = "prix_abonnement1", price_subscription2 = "prix_abonnement2",
             price_issue = "prix_numero", price_ad = "prix_ann", price_notice = "prix_recl",
             circulation = "tirage", editor = "redacteur", director = "directeur", manager = "gerant",
             printer = "imprimeur", ad_agency = "agence_pub",
             pol_republican = "republican_pol", pol_centrist = "centrist_pol", pol_socialist = "socialist_pol",
             pol_conservative = "conservative_pol", pol_monarchist = "monarchist_pol",
             pol_bonapartist = "bonapartist_pol", pol_legitimist = "legitimist_pol",
             pol_orleanist = "orleanist_pol", pol_nationalist = "nationalist_pol", d_political = "political",
             d_non_political = "non_political", d_neutral = "neutral",
             spe_worker = "worker_spe", spe_religious = "religious_spe", spe_agriculture = "agriculture_spe",
             spe_economic = "economic_spe", spe_culture = "culture_spe")
stopifnot(all(names_en %in% names(clean_df)))
clean_df = clean_df %>% rename(all_of(names_en))

# NIVEAUX ADMINISTRATIFS DE LA COMMUNE, COG 2014 (même bloc que 1a_pla_cleanup.R). À partir de com (commune harmonisée), dans comsimp2014 :
#   canton_code_2014         DEP + CT (« 0110 ») ; NA pour une commune répartie entre
#                            plusieurs cantons (CT 98 / 99 : Lyon, Marseille, Rouen…),
#                            repérée par d_canton_multi_2014 = 1
#   arrondissement_code_2014 DEP + AR (« 012 »)
#   department_code_2014     DEP (« 01 », « 2A ») ; department_code (département de l'édition
#                            de l'annuaire, « 1 », « 20 ») ne change pas
#   region_code_2014, region_name_2014   les 22 régions de 2014 (avant la réforme de 2016)
# arrondissement_code (numéro AR de la commune avant harmonisation, étape C) ne change pas.
cog14 = read.csv(paste0(wd_path, "/data/1_raw_data/INSEE_administrative/2014/comsimp2014.csv"),
                 colClasses = "character", fileEncoding = "UTF-8")
names(cog14) <- sub("\\..*$", "", names(cog14))
reg14 = c("11" = "Île-de-France", "21" = "Champagne-Ardenne", "22" = "Picardie", "23" = "Haute-Normandie",
          "24" = "Centre", "25" = "Basse-Normandie", "26" = "Bourgogne", "31" = "Nord-Pas-de-Calais",
          "41" = "Lorraine", "42" = "Alsace", "43" = "Franche-Comté", "52" = "Pays de la Loire",
          "53" = "Bretagne", "54" = "Poitou-Charentes", "72" = "Aquitaine", "73" = "Midi-Pyrénées",
          "74" = "Limousin", "82" = "Rhône-Alpes", "83" = "Auvergne", "91" = "Languedoc-Roussillon",
          "93" = "Provence-Alpes-Côte d'Azur", "94" = "Corse")
cog14 = cog14 %>%
  transmute(com = paste0(DEP, COM),
            # nom de la commune en 2014 : article (ARTMIN sans parenthèses) + NCCENR
            libelle_2014 = {a = gsub("[()]", "", ARTMIN)
                            ifelse(a == "", NCCENR, ifelse(grepl("'$", a), paste0(a, NCCENR), paste(a, NCCENR)))},
            d_canton_multi_2014 = as.numeric(CT %in% c("98", "99")),
            canton_code_2014 = ifelse(CT %in% c("98", "99", ""), NA, paste0(DEP, CT)),
            arrondissement_code_2014 = ifelse(AR == "", NA, paste0(DEP, AR)),
            department_code_2014 = DEP,
            region_code_2014 = REG,
            region_name_2014 = unname(reg14[REG]))
n_avant = nrow(clean_df)
clean_df = clean_df %>% left_join(cog14, by = "com")
stopifnot(nrow(clean_df) == n_avant)
message("[F6] lignes sans niveaux 2014 (sans commune) : ", sum(is.na(clean_df$department_code_2014)))

# CATÉGORIES EN CHAÎNES (comme la PLA) : chaque série d'indicatrices devient une chaîne
# qui liste, dans l'ordre des colonnes, les catégories de la ligne (« republican; centrist »), "" si aucune. pol_categories n'est rempli que
# pour une ligne politique : pol_categories == "" <=> d_political FALSE ou NA. Les
# indicatrices et d_political restent dans la version de travail, pas dans la clean.
cat_string <- function(df, cols) {
  # la catégorie sans le préfixe de sa série (« pol_republican » -> « republican »)
  m = sapply(cols, function(v) ifelse(as.character(df[[v]]) %in% c("TRUE", "1"), sub("^(bnf_)?(pol|theme|lang|spe)_", "", v), ""))
  if (is.null(dim(m))) m = matrix(m, nrow = 1)
  out = apply(m, 1, function(r) paste(r[r != ""], collapse = "; "))
  if (length(out) == 0) character(0) else out
}
pol_en = c("pol_republican", "pol_centrist", "pol_socialist", "pol_conservative", "pol_monarchist",
           "pol_bonapartist", "pol_legitimist", "pol_orleanist", "pol_nationalist")
spe_en = c("spe_worker", "spe_religious", "spe_agriculture", "spe_economic", "spe_culture")
stopifnot(!any(clean_df$d_political %in% TRUE & !apply(clean_df[pol_en] == TRUE, 1, any, na.rm = TRUE)))
clean_df = clean_df %>%
  # « non_political » et « neutral » sont exclusifs : écrits seuls
  mutate(pol_categories = ifelse(d_non_political %in% TRUE, "non_political",
                          ifelse(d_neutral %in% TRUE, "neutral",
                          ifelse(d_political %in% TRUE, cat_string(clean_df, pol_en), ""))),
         spe_categories = cat_string(clean_df, spe_en)) %>%
  relocate(pol_categories, spe_categories, .after = frequency_days)
message("[F7] lignes politiques : ", sum(!clean_df$pol_categories %in% c("", "non_political", "neutral")),
        " ; non_political : ", sum(clean_df$pol_categories == "non_political"),
        " ; neutral : ", sum(clean_df$pol_categories == "neutral"),
        " ; avec une spécialité : ", sum(clean_df$spe_categories != ""))

# department_name_annuaire : nom du département de l'époque (« Ain », « Basses-Alpes »,
# « Charente-Inférieure », « Seine-et-Oise »), lu dans dep_map.csv à partir de
# department_code_annuaire. C'est le département du nom du fichier OCR, sauf pour 428 lignes
# en début de fichier qui appartiennent au département précédent (lu sur la page, ou
# corrigé par la commune) : department_code_annuaire fait foi, le nom le suit.
# Le 75 a deux noms dans dep_map (« Paris », « Seine ») : on garde « Seine », le département
# de l'époque (aucune ligne en 75 de toute façon)
dep_noms_annuaire = dep_map %>% filter(!is.na(dep_num), dep != "", dep != "Paris") %>% distinct(dep_num, dep) %>%
  mutate(dep_num = as.character(as.numeric(dep_num)))
stopifnot(!anyDuplicated(dep_noms_annuaire$dep_num))
# dep_map donne le nom actuel du 04 ; tous les autres noms sont ceux de l'époque
dep_noms_annuaire$dep[dep_noms_annuaire$dep_num == "4"] = "Basses-Alpes"
clean_df = clean_df %>%
  mutate(department_name_annuaire = dep_noms_annuaire$dep[match(as.character(as.numeric(department_code_annuaire)), dep_noms_annuaire$dep_num)])
message("[F10] lignes sans nom de département : ", sum(is.na(clean_df$department_name_annuaire)))

# AIRE DE DIFFUSION DÉDUITE DU TITRE. Même code dans 1a_pla_cleanup.R et 1b_fnd_cleanup.R. Deux versions, l'aire la plus large l'emporte, "" si rien :
#   geo_scope1 (simple)   seulement les noms des échelons et leurs dérivés : région(al),
#                         département(al), arrondissement, canton(al), au singulier et au pluriel
#                         -> region > department > arrondissement > canton
#   geo_scope2 (complexe) national > region > department > arrondissement > canton :
#     national        « France » (sauf « nord / midi / est… de France ») ou « national(e)(s) »
#                     (sauf noms d'organisations : « Fédération nationale »…) ; pas
#                     « nationaliste »
#     region          mot de région ou de province (lookup_tables/geo_mots.csv : Midi, Ouest,
#                     Bretagne, normand…), « départements » au pluriel, « région(al) » ; ville
#                     du journal siège d'une cour d'appel (+ Marseille, Lille, Nantes)
#     department      nom ou adjectif du département DU JOURNAL, « département » au
#                     singulier ; ville du journal préfecture
#     arrondissement  « arrondissement », « pays de / du / des », nom d'un pays (Bessin,
#                     Vexin…) ; ville du journal chef-lieu d'arrondissement l'année de la
#                     ligne (Victor Gay)
#     canton          « canton(al) », « environs » ; ville du journal, quelle qu'elle soit
#   « ville du journal » : le nom (ou un adjectif, ou un ancien nom) de la commune DE LA
#   LIGNE (com), jamais d'une autre commune ; même règle pour le département.
# geo_scopes() rend geo_scope1, geo_scope2 et, pour contrôle, geo_word1 (mot trouvé, version
# simple), geo_rule2 et geo_word2 (règle qui a gagné et mot trouvé, version complexe).
geo_scopes = local({
  # mots de lieu faits à la main : région, pays, adjectifs de départements et de communes
  mots = read.csv(paste0(wd_path, "/1_data_preparation/lookup_tables/geo_mots.csv"),
                  colClasses = "character", fileEncoding = "UTF-8")
  mots$dep[is.na(mots$dep)] = ""

  # communes INSEE 2014 (mêmes codes que les deux bases, Corse en 2A / 2B)
  cs = read.csv(paste0(wd_path, "/data/1_raw_data/INSEE_administrative/2014/comsimp2014.csv"),
                colClasses = "character", fileEncoding = "UTF-8")
  names(cs) = sub("\\..*$", "", names(cs))
  cs = cs %>% transmute(com = paste0(DEP, COM), dep = DEP, nom = clean_title(NCCENR),
                        chef_lieu = as.integer(CHEFLIEU))

  # arrondissements 1871-1914 (Victor Gay), un fichier par année ; codes INSEE 2014
  gay_dir = paste0(wd_path, "/data/1_raw_data/INSEE_administrative/historical/arrondissements/Nomenclatures/")
  gay = bind_rows(lapply(1871:1914, function(y)
    read.csv(paste0(gay_dir, "COG_ARRONDISSEMENTS_", y, ".txt"), colClasses = "character",
             fileEncoding = "latin1") %>% mutate(year = y)))
  chef_arr = unique(paste(gay$year, gay$cl))                       # « année code »
  dep_noms = gay %>% distinct(dep, nom = clean_title(dep_name_prop))
  cl_noms = gay %>% distinct(com = cl, nom = clean_title(cl_name_prop))   # anciens noms (Bourg, Mézières…)

  # préfectures : chef-lieu de département en 2014, sauf les préfectures créées après 1914
  # (91-95 en 1968, Bastia en 1976)
  prefectures = cs$com[cs$chef_lieu >= 3 & !(cs$dep %in% c("91", "92", "93", "94", "95")) & cs$com != "2B033"]

  # capitales régionales : sièges des cours d'appel en 1871-1914, plus Marseille, Lille, Nantes
  cours = data.frame(nom = c("Agen", "Aix-en-Provence", "Amiens", "Angers", "Bastia", "Besancon",
                             "Bordeaux", "Bourges", "Caen", "Chambery", "Dijon", "Douai", "Grenoble",
                             "Limoges", "Lyon", "Montpellier", "Nancy", "Nimes", "Orleans", "Paris",
                             "Pau", "Poitiers", "Rennes", "Riom", "Rouen", "Toulouse",
                             "Marseille", "Lille", "Nantes"),
                     dep = c("47", "13", "80", "49", "2B", "25", "33", "18", "14", "73", "21", "59",
                             "38", "87", "69", "34", "54", "30", "45", "75", "64", "86", "35", "63",
                             "76", "31", "13", "59", "44"))
  cours$com = cs$com[match(paste(clean_title(cours$nom), cours$dep), paste(cs$nom, cs$dep))]
  stopifnot(!anyNA(cours$com))
  capitales = cours$com

  # adjectifs et anciens noms de communes -> code INSEE
  mc = mots %>% filter(type == "commune")
  mc$com = cs$com[match(paste(clean_title(mc$lieu), mc$dep), paste(cs$nom, cs$dep))]
  non_resolus = mc %>% filter(is.na(com))
  if (nrow(non_resolus)) message("[geo] communes de la table non trouvées dans le COG 2014 : ",
                                 paste(unique(non_resolus$lieu), collapse = ", "))
  mc = mc %>% filter(!is.na(com))

  # noms de chaque commune : nom 2014, nom de 1871-1914 (chefs-lieux), forme courte (avant
  # « sur », « en », « les »… : Boulogne-sur-Mer -> boulogne, 4 lettres au moins, pas
  # « saint »), adjectifs et anciens noms de la table
  court = sub(" (sur|en|les|lez|le|la|de|du|des|d|aux|au|sous|et) .*$", "", cs$nom)
  court_ok = court != cs$nom & nchar(court) >= 4 & !court %in% c("saint", "sainte", "notre")
  com_noms = bind_rows(cs %>% select(com, nom), cl_noms,
                       data.frame(com = cs$com[court_ok], nom = court[court_ok]),
                       mc %>% select(com, nom = mot)) %>%
    filter(!is.na(nom), nchar(nom) >= 3) %>% distinct()
  com_noms_l = split(com_noms$nom, com_noms$com)

  # noms de chaque département : nom de 1871-1914 + adjectifs / provinces de la table
  md = mots %>% filter(type == "departement")
  dep_noms = bind_rows(dep_noms, md %>% select(dep, nom = mot)) %>% distinct()
  dep_noms_l = split(dep_noms$nom, dep_noms$dep)

  # motifs sans condition de lieu
  mot_rx = function(m) paste0("(?:^| )(", paste(m, collapse = "|"), ")(?= |$)")
  rx_region = mot_rx(mots$mot[mots$type == "region"])
  rx_pays = mot_rx(c(mots$mot[mots$type == "pays"], "arrondissement", "arrondissements",
                     "pays d", "pays de", "pays du", "pays des"))
  rx_dep_mot = mot_rx("departement")
  # « et de la région », « et sa région », « et environs » en fin de titre : les environs de
  # la ville, pas une région -> canton
  rx_canton = mot_rx(c("canton", "cantons", "cantonal", "cantonale", "cantonaux", "environs", "de region$", "sa region$"))
  # national : « France » sans « nord / midi… de France », « national(e)(s) » sans nom
  # d'organisation (ces expressions sont retirées du texte avant de chercher)
  rx_fr_reg = "(nord|midi|est|ouest|sud|centre|sud ouest|sud est|nord est|nord ouest) (de )?france|north of france"
  rx_nat_org = paste0("(federation|union|association|exposition|defense|parti|parti republicain|assemblee|fete|",
                      "souverainete|solidarite|renovation|action|volonte|revendications|groupes|droit|caisse|",
                      "societe|ligue|syndicat|chambre|comite|congres|loterie|garde|education|travail|souscription) national")
  rx_fr = mot_rx("france")
  rx_nat = mot_rx(c("national", "nationale", "nationaux", "nationales"))

  # le plus long des noms `cand` présent dans `txt` comme mot entier, sinon NA
  name_holds = function(txt, cand) {
    if (is.na(txt) || is.null(cand) || !length(cand)) return(NA_character_)
    hit = cand[vapply(cand, function(c) grepl(paste0("(^| )", c, "( |$)"), txt, perl = TRUE), logical(1))]
    if (length(hit)) hit[which.max(nchar(hit))] else NA_character_
  }
  first_match = function(txt, rx) str_match(txt, rx)[, 2]

  # version complexe. txt : titre nettoyé (clean_title) ; com : code INSEE ; dep :
  # département (« 1 », « 20 ») ; year : année
  geo_infer = function(txt, com, dep, year) {
    dep2 = ifelse(is.na(dep), NA, str_pad(dep, 2, pad = "0"))
    key = paste(txt, com, dep2, year, sep = "|")
    u = !duplicated(key)
    t = txt[u]; cm = com[u]; dp = dep2[u]; yr = year[u]
    w_com = mapply(name_holds, t, com_noms_l[ifelse(is.na(cm), "", cm)], USE.NAMES = FALSE)
    # le nom de la commune trouvé est retiré avant de chercher les autres mots : « Bar-sur-
    # Aube » n'est pas l'Aube, « Salon-de-Provence » pas la Provence
    t2 = ifelse(is.na(w_com), t, str_squish(str_replace(paste0(" ", t, " "), paste0(" ", w_com, " "), " ")))
    w_nat = coalesce(first_match(gsub(rx_fr_reg, " ", t), rx_fr), first_match(gsub(rx_nat_org, " ", t), rx_nat))
    w_region = first_match(t2, rx_region)
    w_pays = first_match(t2, rx_pays)
    w_depmot = first_match(t2, rx_dep_mot)
    w_canton = first_match(t2, rx_canton)
    w_dep = mapply(name_holds, t2, dep_noms_l[ifelse(is.na(dp), "", dp)], USE.NAMES = FALSE)
    rang = case_when(cm %in% capitales ~ "region",
                     cm %in% prefectures ~ "department",
                     paste(yr, cm) %in% chef_arr ~ "arrondissement",
                     TRUE ~ "canton")
    rang_com = ifelse(is.na(w_com), NA, rang)
    scope = case_when(
      !is.na(w_nat) ~ "national",
      !is.na(w_region) | rang_com %in% "region" ~ "region",
      !is.na(w_dep) | !is.na(w_depmot) | rang_com %in% "department" ~ "department",
      !is.na(w_pays) | rang_com %in% "arrondissement" ~ "arrondissement",
      !is.na(w_canton) | rang_com %in% "canton" ~ "canton",
      TRUE ~ "")
    rule = case_when(
      !is.na(w_nat) ~ "mot national",
      !is.na(w_region) ~ "mot de region",
      rang_com %in% "region" ~ "ville : cour d'appel",
      !is.na(w_dep) ~ "nom du departement",
      !is.na(w_depmot) ~ "mot departement",
      rang_com %in% "department" ~ "ville : prefecture",
      !is.na(w_pays) ~ "mot arrondissement / pays",
      rang_com %in% "arrondissement" ~ "ville : sous-prefecture",
      !is.na(w_canton) ~ "mot canton",
      rang_com %in% "canton" ~ "ville : autre commune",
      TRUE ~ NA_character_)
    word = case_when(
      rule == "mot national" ~ w_nat,
      rule == "mot de region" ~ w_region,
      rule %in% c("ville : cour d'appel", "ville : prefecture", "ville : sous-prefecture",
                  "ville : autre commune") ~ w_com,
      rule == "nom du departement" ~ w_dep,
      rule == "mot departement" ~ w_depmot,
      rule == "mot arrondissement / pays" ~ w_pays,
      rule == "mot canton" ~ w_canton,
      TRUE ~ NA_character_)
    i = match(key, key[u])
    data.frame(geo_scope2 = scope[i], geo_rule2 = rule[i], geo_word2 = word[i], stringsAsFactors = FALSE)
  }

  # version simple : « départements » (pluriel) -> department ici (region dans la complexe)
  rx_simple = list(
    region = mot_rx(c("region", "regions", "regional", "regionale", "regionaux", "regionales")),
    department = mot_rx(c("departement", "departements", "departemental", "departementale",
                          "departementaux", "departementales")),
    arrondissement = mot_rx(c("arrondissement", "arrondissements")),
    canton = mot_rx(c("canton", "cantons", "cantonal", "cantonale", "cantonaux", "cantonales")))
  geo_simple = function(txt) {
    w = lapply(rx_simple, function(r) first_match(txt, r))
    scope = case_when(!is.na(w$region) ~ "region", !is.na(w$department) ~ "department",
                      !is.na(w$arrondissement) ~ "arrondissement", !is.na(w$canton) ~ "canton",
                      TRUE ~ "")
    data.frame(geo_scope1 = scope, geo_word1 = coalesce(w$region, w$department, w$arrondissement, w$canton),
               stringsAsFactors = FALSE)
  }

  # txt : texte brut (titre, ou titre + sous-titre)
  function(txt, com, dep, year) {
    t = clean_title(txt)
    bind_cols(geo_simple(t), geo_infer(t, com, as.character(dep), as.character(year)))
  }
})
# titre seul ; geo_word1, geo_rule2, geo_word2 : contrôle, dans la version de travail seulement
.g = geo_scopes(clean_df$title_raw, clean_df$com, clean_df$department_code_annuaire, clean_df$year)
clean_df = clean_df %>% mutate(geo_scope1 = .g$geo_scope1, geo_scope2 = .g$geo_scope2,
                               geo_word1 = .g$geo_word1, geo_rule2 = .g$geo_rule2, geo_word2 = .g$geo_word2)
message("[F13] geo_scope2 : ", paste(names(table(.g$geo_scope2)), table(.g$geo_scope2), collapse = " ; "))

# identifiants et année d'édition en texte (écrits entre guillemets dans le csv)
clean_df = clean_df %>%
  mutate(across(c(newspaper_year_id, newspaper_id, year_edition), ~ as.character(.x)))

# com -> com_2014, dans la version de travail aussi
clean_df = clean_df %>% rename(com_2014 = com)
# identifiant d'observation préfixé par la base, en majuscules : FND_newspaper_year_id
# (PLA_newspaper_mun_year_id dans la PLA) ;
# newspaper_id ne change pas. Dans la version de travail aussi.
clean_df = clean_df %>% rename(FND_newspaper_year_id = newspaper_year_id)

# VERSION DE TRAVAIL : toutes les lignes et toutes les variables (dont celles
# retirées de la version clean ci-dessous)
write.csv(clean_df,
          file = paste0(wd_path, "/data/2_temp_data/fnd_travail.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# VERSION CLEAN, LIGNES RETIRÉES : journaux hors de France (Monaco). Les lignes hors du périmètre de la PLA restent, repérées par d_dept_outside_pla.
message("[F3] lignes retirées : hors de France ", sum(clean_df$d_outside_france),
        " ; lignes hors périmètre PLA gardées : ", sum(clean_df$d_dept_outside_PLA == 1 & !clean_df$d_outside_france))
clean_df = clean_df %>% filter(!d_outside_france)

# VERSION CLEAN, COLONNES RETIRÉES : variables de contrôle (étapes B à D) ; elles
# restent dans la version de travail
clean_df = clean_df %>%
  select(-temp_id, -mun_match_method, -town_source, -d_town_same_page, -d_outside_france,
         -title_link, -d_frequency_interpolated, -d_circulation_moved, -d_realigned,
         -link_score, -link_edition_gap, -d_link_other_mun, -ocr_file, -ocr_row, -ocr_page,
         -com_original, -mun_com_original, -com_main, -town_main, -d_com_harmonized_changed,
         -all_of(pol_en), -all_of(spe_en), -d_political,                               # résumés par pol_categories, spe_categories
         -d_non_political, -d_neutral,                                                 # dans pol_categories
         -geo_word1, -geo_rule2, -geo_word2,                                           # contrôle de geo_scope1 / geo_scope2
         -book_page, -mun_com, -arrondissement_code,
         -d_canton_multi_2014, -canton_code_2014, -arrondissement_code_2014,           # dans communes_2014.csv
         -region_code_2014, -region_name_2014)                                         #       (écrite par 1a_pla_cleanup.R)

# ORDRE DES COLONNES de la version clean ; select() vérifie
# qu'aucune n'est perdue
# variables géo en tête des variables catégoriques
ordre_clean = c("FND_newspaper_year_id", "year", "year_edition", "com_2014", "libelle_2014", "department_code_2014",
                "d_dept_outside_PLA", "d_dept_incomplete_PLA", "libelle_annuaire",
                "department_code_annuaire", "department_name_annuaire", "newspaper_id", "title_raw", "title_clean",
                "founding_year", "frequency_raw", "frequency_days", "price_subscription1", "price_subscription2",
                "price_issue", "price_ad", "price_notice", "circulation", "editor", "director", "manager",
                "printer", "ad_agency", "description", "pol_orientation_raw", "specialty_raw",
                "geo_scope1", "geo_scope2", "pol_categories", "spe_categories")
stopifnot(setequal(ordre_clean, names(clean_df)))
clean_df = clean_df %>% select(all_of(ordre_clean))

write.csv(clean_df,
          file = paste0(wd_path, "/data/3_final_data/fnd_clean.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
