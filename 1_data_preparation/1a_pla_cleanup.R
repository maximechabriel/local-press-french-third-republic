
# 1a. NETTOYAGE DE LA PLA (Presse locale ancienne, BnF)
# Construit le panel PLA : une ligne par notice (ISSN) x commune 2014 x année, 1871-1914.
# Entrées : data/1_raw_data/pla_scraping/ (notices et classification), pla_catalogue/,
#   bnf_catalogue/ (catalogue Intermarc), INSEE_administrative/ (COG 2014 et 2023),
#   1_data_preparation/lookup_tables/ (pla_manual_fix_map.csv, geo_mots.csv).
# Sorties : data/3_final_data/pla_clean.csv et communes_2014.csv (table des
#   communes 2014, lue par 1c et l'analyse).
# Lancé par 0_main.R, dont il utilise wd_path, clean_title() et n_workers(). Les fichiers
# d'entrée ne sont jamais modifiés.

# DATA #####

# Notices of the Presse locale ancienne
raw = read_delim("data/1_raw_data/pla_scraping/pla_scraping_output.csv", delim = "|",
                 col_types = cols(.default = "c"), na = character(), trim_ws = FALSE)

# BnF lists of the notices by political orientation, language and theme
classification = read_csv("data/1_raw_data/pla_scraping/pla_classification.csv", col_types = cols(.default = "c"))

# Hand fixes
fixes = read_csv("1_data_preparation/lookup_tables/pla_manual_fix_map.csv",
                 col_types = cols(.default = "c"), na = character())

# BnF catalogue records (start and end years in field 008)
# lecture par arrow si duckdb n'est pas installé (même table : colonnes 003 et 008)
if (requireNamespace("duckdb", quietly = TRUE)) {
  con = DBI::dbConnect(duckdb::duckdb())
  intermarc = DBI::dbGetQuery(con, 'SELECT "003" AS ark, "008" AS f008 FROM
    read_parquet(\'data/1_raw_data/bnf_catalogue/intermarc_catalogue_periodique.parquet\')')
  DBI::dbDisconnect(con, shutdown = TRUE)
} else {
  intermarc = arrow::read_parquet("data/1_raw_data/bnf_catalogue/intermarc_catalogue_periodique.parquet",
                                  col_select = c("003", "008")) %>%
    as.data.frame() %>%
    transmute(ark = `003`, f008 = `008`)
}

# PLA catalogue export (start and end years, for the notices missing from the BnF records)
catalogue = read_delim("data/1_raw_data/pla_catalogue/all_newspapers.csv", delim = ";",
                       locale = locale(encoding = "CP850"), col_types = cols(.default = "c"), na = character())

# Communes
insee = read_dta("data/1_raw_data/INSEE_administrative/2023/INSEE_commune_2023_COM.dta") %>%
  zap_labels() %>%
  mutate(territoire = as.integer(territoire))
insee_cols = c("typecom", "com", "reg", "dep", "ctcd", "arr", "tncc", "ncc", "nccenr", "can", "comparent")

# MANUAL FIXES #####

# Every hand-made fix is defined here, and applied in the AUTOMATIC CLEANUP at the step
# it belongs to (lines marked "MANUAL"): some only work there, e.g. a town fix that runs
# before the rule that blanks the names containing a "."

## FIX MAP #####

# One row a fix: towns (city) and départements (departement), applied after one of the
# generic town rules (segment); end years (end_year); periods of newspapers without ISSN
# (no_issn_period); frequency texts (frequency_text); years read in the frequency
# (frequency_years). The source column orders the town fixes of each group of notices
fix_rows <- function(step_name) filter(fixes, step %in% step_name)

# Exact rewrites, in map order (a later row can fix an earlier one again)
apply_rewrites <- function(x, rows) {
  for (i in seq_len(nrow(rows))) x[x == rows$match[i]] <- rows$value[i]
  x
}

## ONE-OFF FIXES #####

# The catalogue export lists L'Écho du Buëch twice: we drop the copy without end year
drop_buech_copy <- function(catalogue) {
  filter(catalogue, !(str_detect(titre_principal, "^.?cho du Bu.ch$") & is.na(annee_fin)))
}

# Three periods whose years are run together
fix_fused_periods <- function(x) x %>%
  str_replace_all(fixed("17881789"), "1788-1789") %>%
  str_replace_all(fixed("-1802-1805"), "1802-1805") %>%
  str_replace_all(fixed("18771890"), "1877-1890")

# A start year read as "872" or "11872" is 1872
start_872 <- function(d) d %>% str_replace_all(fixed("872"), "1872") %>% str_replace_all(fixed("11872"), "1872")

# Start years read as "1" or "19" are blanked
blank_bad_start <- function(d) { d[d %in% c("1", "19")] <- ""; d }

# Two notices of La Seine-Maritime (Le Havre, 1881, no ISSN) are the same newspaper: we
# drop the copy without subtitle
drop_seine_maritime_copy <- function(df) {
  is_copy = startsWith(df$num_issn, "num_issn_NEW_") & df$periode_parution == "1881" &
    df$titrecontent == "La Seine-Maritime" & df$textecontent == ""
  df[!is_copy, ]
}

## TOWN RULES #####

# Added to the town fixes of each group of notices: "Bagnères" in Hautes-Pyrénées is
# Bagnères-de-Bigorre, elsewhere Bagnères-de-Luchon; "Vic" is placed by département,
# before any other "Vic" fix
extra_town_fixes <- function(rows, group, pass_n) {
  bigorre = rows %>%
    filter(step == "city", match == "Bagnères") %>%
    mutate(if_departement = "65", value = "Bagnères-de-Bigorre")
  vic = tibble(step = "city", pass = pass_n, segment = "18", match = "Vic",
               if_departement = c("54", "57", "15", "32"),
               value = c("Vic-sur-Seille", "Vic-sur-Seille", "Vic-sur-Cère", "Vic-Fezensac"),
               source = paste0(group, ":0"))
  bind_rows(vic, bigorre, rows)
}

# AUTOMATIC CLEANUP #####

# "a > b", a missing value being larger than any number
greater <- function(a, b) (is.na(a) & !is.na(b)) | (!is.na(a) & !is.na(b) & a > b)

# The key of a newspaper without ISSN: its title and period
no_issn_key <- function(title, period) paste("NEW", title, period, sep = "\r")

# For each value, the smallest value of x larger than it
next_later <- function(x) { u = sort(unique(x)); c(u[-1], NA)[match(x, u)] }

## NOTICES #####

# Start and end years of the catalogue export
catalogue = catalogue %>%
  transmute(num_issn = ISSN,
            titre_principal = `Titre sans l'article initial`,
            annee_debut = suppressWarnings(as.numeric(if_else(str_detect(`année de début`, "[^0-9]"), ".", `année de début`))),
            annee_fin = suppressWarnings(as.numeric(if_else(str_detect(`année de fin`, "[^0-9]"), ".", `année de fin`)))) %>%
  distinct() %>%
  drop_buech_copy() %>%                                          # MANUAL
  filter(num_issn != "") %>%
  select(num_issn, annee_debut, annee_fin)
stopifnot(!anyDuplicated(catalogue$num_issn))

# Start and end years of the BnF catalogue records. An end with unknown digits ("184.") is
# at most the last year it can be (1849)
year4 <- function(x) suppressWarnings(as.numeric(if_else(str_detect(x, "^\\d{4}$"), x, NA_character_)))
latest <- function(x) suppressWarnings(as.numeric(if_else(str_detect(x, "^\\d{1,3}\\.+$") & nchar(x) == 4,
                                                          str_replace_all(x, fixed("."), "9"), NA_character_)))
intermarc = intermarc %>%
  transmute(ark = str_extract(ark, "cb\\w+"),
            im_debut = year4(substr(f008, 9, 12)),
            im_fin = coalesce(year4(substr(f008, 14, 17)), latest(substr(f008, 14, 17))),
            im_found = TRUE)
stopifnot(!anyDuplicated(intermarc$ark))

# One row a notice and département
pla = raw %>%
  transmute(num_issn = str_extract(num_issn, "^[^;]*"),   # The first ISSN when there are several
            titrecontent = title,
            textecontent = subtitle,
            numeration = `Numérotation`,
            ville_bold,
            territoire_raw = territoire,
            periode_parution = `Période de parution`,
            format = Format,
            frequence_parution = `Fréquence de parution`,
            numerisation_liens,                   # Digitised issues: Gallica and other libraries
            ark = str_extract(link, "cb\\w+")) %>%
  separate_longer_delim(territoire_raw, ";") %>%
  mutate(id_scrapped = row_number(), .before = 1)
pla$territoire = suppressWarnings(as.integer(pla$territoire_raw))

## PUBLICATION DATES #####

strip_period <- function(p) p %>%
  str_replace_all(fixed("["), "") %>%
  str_replace_all(fixed("]"), "") %>%
  str_replace_all(fixed("?"), "") %>%
  str_replace_all(fixed(" -"), "-") %>%
  str_replace_all(fixed("- "), "-") %>%
  str_trim()

clean_dates <- function(periode) {
  cp = strip_period(periode)
  # A format, not a date
  cp[str_detect(cp, fixed("cm"))] = ""
  cp = str_replace_all(cp, fixed("/"), "-")
  final = str_remove_all(cp, "[^0-9.-]")
  final[str_detect(cp, fixed("."))] = ""
  final = fix_fused_periods(final)                             # MANUAL
  parts = str_split_fixed(final, "-", 3)
  debut = start_872(parts[, 1]) %>% blank_bad_start()          # MANUAL
  fin = apply_rewrites(parts[, 2], fix_rows("end_year"))       # MANUAL: fix map, end_year
  fin[nchar(fin) != 4] = ""
  # When the start is missing, we take the end
  debut[debut == ""] = fin[debut == ""]
  tibble(debut_parution = suppressWarnings(as.numeric(debut)),
         fin_parution = suppressWarnings(as.numeric(fin)))
}

pla = bind_cols(pla, clean_dates(pla$periode_parution))

## COMMUNES MATCH #####

# One row a bold item of the town field. The notices fall in three groups, cleaned
# separately: one town (2.a), several towns (2.b), several towns with dates between them (2.c)
villes = pla %>%
  # The newspaper: its ISSN, or else its key
  mutate(paper = if_else(num_issn != "", num_issn, no_issn_key(titrecontent, periode_parution))) %>%
  select(id_scrapped, num_issn, paper, territoire, ville_bold) %>%
  mutate(ville = str_split(ville_bold, fixed(";"))) %>%
  select(-ville_bold) %>%
  unnest_longer(ville) %>%
  group_by(id_scrapped) %>%
  mutate(group = case_when(sum(ville != "") <= 1 ~ "2.a",
                           any(str_detect(ville, "[0-9]")) ~ "2.c",
                           TRUE ~ "2.b")) %>%
  ungroup() %>%
  filter(ville != "")

# Each town's own dates, from the order of the items: "A;1968-1977;B" is "A puis
# (1968-1977) B", so A until 1968 and B over 1968-1977 (the year of a move counts in both
# towns). A town before the first date runs from the notice's start, and the towns after
# the last date run on to the notice's end (NA). A date with no town after it is not a move
# ("Rouen;1901-1904")
year_rx = "\\b(1[5-9]\\d\\d|20\\d\\d)\\b"
town_dates <- function(ville) {
  is_d = str_detect(ville, year_rx)
  is_d = is_d & rev(cumsum(rev(!is_d))) > 0                    # A town follows the date
  y = lapply(str_extract_all(ville[is_d], year_rx), as.numeric)
  open = str_detect(str_remove_all(ville[is_d], "[\\[\\]? ]"), "-$")
  ds = vapply(y, function(v) v[1], numeric(1))
  de = vapply(seq_along(y), function(i) if (length(y[[i]]) > 1) max(y[[i]]) else if (open[i]) NA_real_ else y[[i]][1], numeric(1))
  de = if_else(is.na(de), c(ds[-1], NA), de)                   # "1950-": until the next move
  de[length(de)] = NA_real_                                    # The last towns run on to the notice's end
  seg = cumsum(is_d)
  list(from = if_else(seg == 0, NA_real_, c(ds, NA)[pmax(seg, 1)]),
       to = if_else(seg == 0, c(ds, NA)[1], c(de, NA)[pmax(seg, 1)]))
}
villes = villes %>%
  group_by(id_scrapped) %>%
  mutate(town_from = if (group[1] == "2.c") town_dates(ville)$from else NA_real_,
         town_to = if (group[1] == "2.c") town_dates(ville)$to else NA_real_) %>%
  ungroup() %>%
  # We drop the dates between the towns
  filter(!(group == "2.c" & str_detect(ville, "[0-9]"))) %>%
  distinct()

# The 18 generic cleaning rules, in order: the town fixes of the map run after rule 10, 11
# or 18 (column segment)
generic_rules = list(
  function(x) str_replace_all(x, fixed("[s.l.]"), ""),
  function(x) str_replace_all(x, fixed("[S.l.]"), ""),
  function(x) if_else(str_detect(x, fixed("&")), "", x),
  function(x) str_replace_all(x, fixed("On s'abonne, à "), ""),
  function(x) if_else(str_detect(x, "[0-9]"), "", x),
  function(x) str_remove_all(x, "\\(.+?\\)"),
  function(x) str_replace_all(x, fixed("("), ""),
  function(x) str_replace_all(x, fixed(")"), ""),
  function(x) str_replace_all(x, fixed("[s.l. ]"), ""),
  function(x) if_else(str_detect(x, fixed(", par ")), str_replace(x, "^.*?, par ", ""), x),
  function(x) if_else(str_detect(x, fixed(".")), "", x),
  function(x) str_replace_all(x, fixed("[?]"), ""),
  function(x) str_replace_all(x, fixed(" ?"), ""),
  function(x) str_replace_all(x, fixed("?"), ""),
  function(x) str_replace_all(x, fixed("["), ""),
  function(x) str_replace_all(x, fixed("]"), ""),
  function(x) str_replace_all(x, fixed("A "), ""),
  function(x) str_trim(x)
)

# The town and département fixes of one group of notices, in the order of the map's source
# column (a fix listed at several positions runs at each of them)
fixes_of <- function(group, pass_n) {
  rx = paste0(str_replace(group, fixed("."), "\\."), ":(\\d+)")
  fix_rows(c("city", "departement")) %>%                         # MANUAL: fix map, city and departement
    filter(pass == pass_n, str_detect(source, rx)) %>%
    extra_town_fixes(group, pass_n) %>%                          # MANUAL: town rules
    mutate(line = lapply(str_match_all(source, rx), function(m) as.integer(m[, 2]))) %>%
    unnest_longer(line) %>%
    arrange(line)
}

apply_city_fixes <- function(df, rows) {
  for (i in seq_len(nrow(rows))) {
    r = rows[i, ]
    hit = df$ville_clean == r$match
    if (r$if_departement != "") hit = hit & df$territoire %in% as.integer(r$if_departement)
    if (r$step == "city") df$ville_clean[hit] = r$value else df$territoire[hit] = as.integer(r$value)
  }
  df
}

match_insee <- function(df) left_join(select(df, -any_of(c("libelle", insee_cols))),
                                      select(insee, libelle, territoire, all_of(insee_cols)),
                                      by = c("ville_clean" = "libelle", "territoire"))

clean_group <- function(df, group) {
  rows = fixes_of(group, "1")
  df$ville_clean = df$ville
  for (k in seq_along(generic_rules)) {
    df$ville_clean = generic_rules[[k]](df$ville_clean)
    df = apply_city_fixes(df, filter(rows, segment == as.character(k)))   # MANUAL: town fixes after rule k
  }
  df = df %>%
    filter(ville_clean != "") %>%
    rename(libelle_bnf = ville) %>%                               # nom brut de la notice, gardé
    distinct() %>%
    match_insee()
  # Several towns: a second round of fixes for the towns still unmatched, except a town
  # matched for the same newspaper
  if (group == "2.b") {
    df = df %>%
      group_by(paper, ville_clean) %>%
      filter(!(is.na(com) & any(!is.na(com)))) %>%
      ungroup()
    df = bind_rows(filter(df, !is.na(com)),
                   df %>%
                     filter(is.na(com)) %>%
                     apply_city_fixes(fixes_of("2.b", "2")) %>%       # MANUAL: second round
                     match_insee())
  }
  filter(df, !is.na(com))
}

villes = bind_rows(lapply(c("2.a", "2.b", "2.c"), function(g) clean_group(filter(villes, group == g), g))) %>%
  rename(libelle = ville_clean) %>%
  # libelle_bnf : les écritures brutes d'une même commune pour un même journal, toutes
  # notices confondues, réunies par « ; » (une seule valeur par journal x commune, pour ne
  # créer aucune ligne de plus plus bas)
  group_by(paper, com) %>%
  mutate(libelle_bnf = paste(unique(str_squish(libelle_bnf)), collapse = "; ")) %>%
  ungroup() %>%
  # A town listed twice keeps its earliest start and latest end
  group_by(id_scrapped, com) %>%
  mutate(town_from = if (any(is.na(town_from))) NA_real_ else min(town_from),
         town_to = if (any(is.na(town_to))) NA_real_ else max(town_to)) %>%
  ungroup() %>%
  select(id_scrapped, libelle, libelle_bnf, territoire, all_of(insee_cols), town_from, town_to) %>%
  distinct()

pla = pla %>%
  select(-territoire, -ville_bold, -territoire_raw) %>%
  inner_join(villes, by = "id_scrapped", relationship = "one-to-many") %>%
  distinct()

## CATALOGUE DATES AND NEWSPAPERS WITHOUT ISSN #####

# Missing or inverted dates are taken from the catalogue
fill_dates <- function(df) df %>%
  mutate(fin_parution = if_else(is.na(fin_parution) & !is.na(annee_fin), annee_fin, fin_parution),
         inverted = greater(debut_parution, fin_parution),
         debut_parution = if_else(inverted, annee_debut, debut_parution),
         fin_parution = if_else(inverted, annee_fin, fin_parution),
         debut_parution = if_else(is.na(debut_parution) & !is.na(annee_debut), annee_debut, debut_parution)) %>%
  select(-annee_debut, -annee_fin, -inverted)

# The catalogue years come from the BnF catalogue records when the notice is there
with_intermarc <- function(df) df %>%
  left_join(intermarc, by = "ark") %>%
  mutate(annee_debut = if_else(im_found %in% TRUE, im_debut, annee_debut),
         annee_fin = if_else(im_found %in% TRUE, im_fin, annee_fin)) %>%
  select(-im_debut, -im_fin, -im_found)

# Newspapers with an ISSN
with_issn = pla %>%
  filter(num_issn != "") %>%
  left_join(catalogue, by = "num_issn") %>%
  with_intermarc() %>%
  fill_dates()

# Newspapers without ISSN: the period is cleaned its own way
cp = strip_period(pla$periode_parution[pla$num_issn == ""]) %>%
  apply_rewrites(fix_rows("no_issn_period"))                     # MANUAL: fix map, no_issn_period
parts = str_split_fixed(cp, "-", 3)
d2 = start_872(parts[, 1])                                       # MANUAL
d2[d2 == ""] = parts[d2 == "", 2]
without_issn = pla %>%
  filter(num_issn == "") %>%
  mutate(debut_parution = suppressWarnings(as.numeric(d2)),
         fin_parution = suppressWarnings(as.numeric(parts[, 2]))) %>%
  distinct(across(-c(id_scrapped, ark)), .keep_all = TRUE) %>%
  mutate(annee_debut = NA_real_, annee_fin = NA_real_) %>%
  with_intermarc() %>%
  fill_dates()

# A newspaper without ISSN is identified by the BnF ark of its notice (the smallest if
# several notices share its key), or else by its rank among the keys
without_issn$paper = no_issn_key(without_issn$titrecontent, without_issn$periode_parution)
new_id = without_issn %>%
  distinct(paper, titrecontent, periode_parution) %>%
  arrange(titrecontent, periode_parution) %>%
  mutate(n = row_number())
ark_of = without_issn %>%
  filter(!is.na(ark)) %>%
  summarise(ark = min(ark), .by = paper)
new_id = new_id %>%
  left_join(ark_of, by = "paper") %>%
  mutate(n = coalesce(ark, as.character(n)))
stopifnot(!anyDuplicated(new_id$paper), !anyDuplicated(new_id$n))
without_issn$num_issn = paste0("num_issn_NEW_", new_id$n[match(without_issn$paper, new_id$paper)])
# The key used to match the towns and the id given here are the same newspaper, one for one
stopifnot(without_issn %>% summarise(ok = all(n_distinct(num_issn) == 1), .by = paper) %>% pull(ok) %>% all(),
          without_issn %>% summarise(ok = all(n_distinct(paper) == 1), .by = num_issn) %>% pull(ok) %>% all())
without_issn$paper = NULL

# We drop the notice id: a newspaper listed in two notices becomes one
pla = bind_rows(with_issn, without_issn) %>%
  select(-id_scrapped, -ark)

# A one-year period still without an end ends that same year
one_year = !str_detect(strip_period(pla$periode_parution), "-") & is.na(pla$fin_parution)
pla$fin_parution[one_year] = pla$debut_parution[one_year]

# FONDATION, comme dans l'annuaire : première année de parution du journal, lue dans
# ses notices (période de parution, sinon catalogue). Prise ici, avant que debut_parution
# ne soit découpée par sous-période de fréquence et par ville. NA si aucune date.
pla = pla %>%
  group_by(num_issn) %>%
  mutate(fondation = suppressWarnings(min(debut_parution, na.rm = TRUE)),
         fondation = if_else(is.finite(fondation), fondation, NA_real_)) %>%
  ungroup()

## POLITICAL ORIENTATION, LANGUAGE, THEMES #####

web_cols = paste0("news_", c("anar", "anti", "bona", "comm", "cons", "demo", "mona", "nati", "orle", "radi", "repu", "soci",
                             "germ", "engl", "basq", "bret", "cors", "span", "ital", "oill", "occi", "poli",
                             "vete", "cath", "prot", "wome", "humo", "illu", "real", "work", "regi", "arts", "unio", "tour", "wine", "agri"),
                  "_web")

# The BnF's lists, matched to the notices on their link: a notice is its newspaper's first
# ISSN, or its num_issn_NEW_ id
web_name = c(anarchiste = "anar", anticlericale = "anti", bonapartiste = "bona", communiste = "comm",
             conservateurs = "cons", democrate = "demo", `monarchiste-legitimiste` = "mona",
             nationaliste = "nati", orleaniste = "orle", radicaux = "radi", republicains = "repu",
             socialiste = "soci",
             allemand = "germ", anglais = "engl", basque = "basq", breton = "bret", `langue-corse` = "cors",
             espagnol = "span", italien = "ital", patois = "oill", occitan = "occi", polonais = "poli",
             agriculture = "agri", `anciens-combattants` = "vete", `eglise-catholique` = "cath",
             protestants = "prot", femmes = "wome", `humour-satirique` = "humo", `journaux-illustres` = "illu",
             immobilier = "real", ouvriers = "work", originaires = "regi", spectacles = "arts",
             syndicats = "unio", `tourisme-thermalisme` = "tour", viticole = "wine")
web = classification %>%
  inner_join(raw %>% transmute(link, issn = str_extract(num_issn, "^[^;]*")), by = "link") %>%
  transmute(num_issn = if_else(issn != "", issn, paste0("num_issn_NEW_", str_extract(link, "cb\\w+"))),
            col = paste0("news_", web_name[category], "_web")) %>%
  distinct() %>%
  mutate(flag = 1) %>%
  pivot_wider(names_from = col, values_from = flag, values_fill = 0)
stopifnot(all(names(web)[-1] %in% web_cols))
web[setdiff(web_cols, names(web))] = 0

pla = pla %>%
  left_join(web, by = "num_issn") %>%
  mutate(across(all_of(web_cols), ~ coalesce(as.numeric(.x), 0)))

# Keyword flags from the title and subtitle. The titles are lowered and their accents split
# off, then every non-ASCII character is dropped ("œuvre" -> "uvre")
lower_ascii <- function(x) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)
trim_ascii <- function(x) str_remove_all(x, "^ +| +$")
ascii_title <- function(x) x %>%
  lower_ascii() %>%
  trim_ascii() %>%
  stri_trans_nfd() %>%
  str_remove_all("[^\\x01-\\x7F]") %>%
  lower_ascii() %>%
  trim_ascii() %>%
  str_replace("^(le |la |l')", "") %>%
  trim_ascii()

pla = pla %>%
  mutate(titrecontent_clean = ascii_title(titrecontent),
         textecontent_clean = ascii_title(textecontent))

# TITRES, mêmes noms et même codage que l'annuaire : titre_brut = titre tel que dans
# la notice ; titre = clean_title(titre_brut) (0_main.R : minuscules, sans accents, « œ »
# -> « oe », ponctuation -> espace, articles le/la/les/l' retirés partout). Idem pour le
# sous-titre (sous_titre_brut, sous_titre). titrecontent_clean (ascii_title) n'est pas
# dans la sortie.
# Ligatures remplacées avant clean_title : iconv(ASCII//TRANSLIT) sous Windows donne « o »
# pour « œ » (« œuvres » -> « ouvres »), comme dans l'annuaire
lig <- function(x) str_replace_all(x, c("œ" = "oe", "Œ" = "Oe", "æ" = "ae", "Æ" = "Ae"))
pla = pla %>%
  mutate(titre_brut = titrecontent,
         titre = clean_title(lig(titrecontent)),
         sous_titre_brut = na_if(textecontent, ""),
         sous_titre = clean_title(lig(sous_titre_brut)))
# COURANTS POLITIQUES : les 9 courants de l'annuaire, avec les mêmes motifs et les mêmes
# règles que 1b_fnd_cleanup.R (les deux copies doivent rester identiques) : republican_pol,
# centrist_pol, socialist_pol, conservative_pol, monarchist_pol, bonapartist_pol,
# legitimist_pol, orleanist_pol, nationalist_pol, political (TRUE / FALSE / NA, comme
# l'annuaire). La PLA n'a pas de colonne d'orientation : le texte lu est titre + sous-titre
# (comme l'annuaire lit titre + description quand orientation_pol est vide). Les catégories
# BnF (news_*_web) sont gardées à part.

# --- motifs : les mêmes que dans l'annuaire ---
rallie_pattern = "rallie(e|s|es)?( |$)"
republican_patterns_pol <- c("republi", "democrat", "opportunist", "radical", "progress", "gauche",
                             "anti ?cleric", rallie_pattern)
centrist_patterns_pol <- c("opportunist", "modere", "centre gauche", "libera",
                           "progress")     # aussi républicain ; « indépendant » = sans parti, pas centriste
socialist_patterns_pol <- c("socialis", "anarch",
                            "collectivis", "libertaire", "parti ouvrier")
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
nationalist_patterns_pol <- c(
  "nationalis", "antisem", "antiju", "anti sem", "anti ju",   # « anti-juif » : le trait d'union devient une espace
  "action fr", "boulangis",
  "revisionnis")   # sur toute la période
groups_pol = list(republican_pol = republican_patterns_pol, centrist_pol = centrist_patterns_pol,
                  socialist_pol = socialist_patterns_pol, conservative_pol = conservative_patterns_pol,
                  monarchist_pol = monarchist_patterns_pol, bonapartist_pol = bonapartist_patterns_pol,
                  legitimist_pol = legitimist_patterns_pol, orleanist_pol = orleanist_patterns_pol,
                  nationalist_pol = nationalist_patterns_pol)

# --- même fonction que l'annuaire : motif en début de mot, pas précédé de anti / contre /
# nonx, et pas seulement dans le nom de la commune du journal ---
match_group <- function(text, town, patterns) {
  ut = unique(text); it = match(text, ut)
  uw = unique(town); iw = match(town, uw)
  out = rep(FALSE, length(text))
  for (p in patterns) {
    hit = str_detect(ut, paste0("(^| )", p)) & !str_detect(ut, paste0("(^| )(anti|contre|contr|nonx) ?", p))
    in_town = str_detect(uw, paste0("(^| )", p))
    out = out | ((hit[it] %in% TRUE) & !(in_town[iw] %in% TRUE))
  }
  out
}

# texte = titre + sous-titre (clean_title, ligatures remplacées) ; négation « ancien
# (organe / journal / parti) … » comme l'annuaire (« combat … » n'y est lu que dans
# orientation_pol, absente de la PLA) ; ville = nom INSEE de la commune
.txt_pol = clean_title(paste(ifelse(is.na(pla$titrecontent), "", lig(pla$titrecontent)),
                             ifelse(is.na(pla$textecontent), "", lig(pla$textecontent)), sep = " "))
.txt_pol = str_replace_all(.txt_pol, "(^| )(?<!plus )(ancien|ancienne|anciens|anciennes) (organe |journal |parti )?", "\\1nonx ")
.town = clean_title(ifelse(is.na(pla$libelle), "", pla$libelle))
for (g in names(groups_pol)) pla[[g]] = match_group(.txt_pol, .town, groups_pol[[g]])
pol_cols = names(groups_pol)
message("[P5] lignes qui ne sont plus républicaines (monarchistes) : ", sum(pla$republican_pol & pla$monarchist_pol))
# deux statuts exclusifs, écrits seuls dans pol_categories :
#   non_political : « non politique » explicite, même si un courant est trouvé
#   neutral       : « neutre », « incolore », « indépendant » sans aucun courant (et pas
#                   non_political)
pla$.neutral_txt = match_group(.txt_pol, .town, c("neutre", "incolore", "independ"))
pla = pla %>%
  mutate(republican_pol = republican_pol & !monarchist_pol,
         political = republican_pol | centrist_pol | socialist_pol | conservative_pol | monarchist_pol |
           bonapartist_pol | legitimist_pol | orleanist_pol | nationalist_pol,
         .non_pol = str_detect(.txt_pol, "non pol|pas de politique|sans politique|ni politique|apolitique") %in% TRUE,
         non_political = .non_pol,
         neutral = !political & !.non_pol & .neutral_txt,
         across(all_of(pol_cols), ~ ifelse(!political & !non_political & !neutral, NA, .x)),
         political = ifelse(non_political | neutral, FALSE, political)) %>%
  select(-.non_pol, -.neutral_txt)

## FREQUENCY #####

# FRÉQUENCE : periodnum = nombre de jours entre deux numéros, comme dans l'annuaire
# (1 quotidien, 3.5 bihebdomadaire, 7 hebdomadaire, 15.25 bimensuel, 30.5 mensuel, 365
# annuel...), lue par la même fonction get_period que dans
# 1b_fnd_cleanup.R. La PLA écrit les fréquences en toutes lettres et avec accents : le texte est
# mis en minuscules ASCII et quelques tournures propres à la PLA sont réécrites avant
# (« tous les jours », « une semaine sur deux », « les lundi et jeudi », « décadaire »,
# « biennal »...). « Irrégulier », « périodicité variable » : NA, comme dans l'annuaire.
# Plusieurs fréquences la même année (« Mensuel ; bimensuel » sans date) : les valeurs
# sont séparées par « ; », de la plus courte à la plus longue (« 15.25;30.5 ») ;
# periodnum est donc du texte. Une fréquence datée (« bihebdomadaire (1882-1886) ») ne
# vaut que pour ses années (dimension panel).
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
    !is.na(t_j) ~ t_j,
    !is.na(t_m) ~ t_m,
    !is.na(t_a) ~ t_a,
    TRUE ~ NA_real_
  )
}

# Texte PLA -> get_period, après réécriture des tournures propres à la PLA.
freq_jours <- function(part) {
  x = part %>% str_to_lower() %>%
    str_replace_all(c("œ" = "oe", "æ" = "ae")) %>%
    iconv(from = "UTF-8", to = "ASCII//TRANSLIT") %>%
    str_remove_all("\\([^0-9]*\\)") %>%
    str_replace_all("[\\[\\]?]", "") %>%
    str_squish()
  jours = "(lundi|mardi|mercredi|jeudi|vendredi|samedi|dimanche)s?"
  n_jours = str_count(x, paste0("\\b", jours, "\\b"))
  x = x %>% str_replace_all(c(
    "\\b(tous les jours|chaque jour|par jour)\\b" = "quotidien",
    "\\b(1|un) jour sur (2|deux)\\b" = "tous les 2 jours",
    "\\b(1|une) semaine sur (2|deux)\\b" = "tous les 14 jours",
    "\\btoutes les (2|deux) semaines\\b" = "tous les 14 jours",
    "\\btoutes les (3|trois) semaines\\b" = "tous les 21 jours",
    "\\bn ?o?s? par\\b" = "numeros par",
    "\\b(\\d+|[a-z]+) jours par semaine\\b" = "\\1 fois par semaine",
    "\\bquadri[- ]?hebdomadaire" = "4 fois par semaine",
    "\\bbimenuel" = "bimensuel",
    "\\bhedomadaire" = "hebdomadaire"))
  base = get_period(x)
  out = case_when(
    !is.na(base) ~ base,
    str_detect(x, "\\b(semi|bi)[- ]?decad") ~ 5,
    str_detect(x, "\\btri[- ]?decad") ~ 10 / 3,
    str_detect(x, "\\d+ fois par decade") ~ 10 / as.numeric(str_match(x, "(\\d+) fois par decade")[, 2]),
    str_detect(x, "decad") ~ 10,
    str_detect(x, "\\bbiennal") ~ 730,
    str_detect(x, "\\btriennal") ~ 1095,
    n_jours >= 2 ~ 7 / n_jours,                          # « les lundi et jeudi » -> 3.5
    n_jours == 1 & str_detect(x, "\\b(parait|paraissant|publie)\\b") ~ 7,   # « paraît le dimanche »
    TRUE ~ NA_real_)
  out
}

# plusieurs fréquences dans un même fragment (« Mensuel ou bimestriel »,
# « Hebdomadaire l'hiver et mensuel l'été », « De mensuel à trihebdomadaire »,
# « Hebdomadaire ou mensuel ou irrégulier ») : le fragment est coupé sur « ou », « et »,
# « , » et « à » ; si au moins deux morceaux sont lisibles, leurs valeurs sont gardées
# séparées par « ; » (« 7;30.5 »). Sinon le texte entier est lu (« deux ou trois fois par
# semaine » -> 2.8 et « les lundi et jeudi » -> 3.5, comme dans l'annuaire). Renvoie du texte.
freq_options <- function(part) {
  u = unique(part)                                              # chaque texte lu une fois
  vapply(u, function(p) {
    opts = str_split(p, regex(" ou | et |, | à ", ignore_case = TRUE))[[1]]
    if (length(opts) > 1) {
      v = freq_jours(opts)
      if (sum(!is.na(v)) >= 2) return(paste(sort(unique(round(v[!is.na(v)], 2))), collapse = ";"))
    }
    v = freq_jours(p)
    if (is.na(v)) NA_character_ else as.character(round(v, 2))
  }, character(1), USE.NAMES = FALSE)[match(part, u)]
}

# Valeurs de periodnum réunies (texte « a;b »), de la plus courte à la plus longue
comb_freq <- function(x) {
  v = suppressWarnings(as.numeric(unlist(str_split(na.omit(x), fixed(";")))))
  v = sort(unique(round(v[!is.na(v)], 2)))
  if (length(v)) paste(v, collapse = ";") else NA_character_
}

# All distinct years 1600-2099 written in a text, in increasing order
years_in <- function(x) vapply(x, function(s) {
  w4 = stri_match_all_regex(s, "(?=([0-9]{4}))")[[1]][, 2]
  w4 = w4[!is.na(w4) & w4 >= "1600" & w4 <= "2099"]
  paste(sort(unique(as.integer(w4))), collapse = " ")
}, character(1), USE.NAMES = FALSE)

# One row a frequency statement ("Hebdomadaire ; quotidien (1914-1918)" -> two rows)
pla = pla %>%
  mutate(.fid = row_number(),
         frequence_parution_original = frequence_parution,
         part = frequence_parution %>%
           str_trim() %>%
           str_replace_all(fixed("  "), " ") %>%
           apply_rewrites(fix_rows("frequency_text")) %>%       # MANUAL: fix map, frequency_text
           str_split(fixed(";"))) %>%
  unnest_longer(part) %>%
  mutate(part = str_split(part, fixed("puis "))) %>%
  unnest_longer(part) %>%
  mutate(part = str_trim(part)) %>%
  distinct() %>%
  filter(!(frequence_parution_original != "" & part == ""))

# jours entre deux numéros, par fragment. Un fragment qui n'est qu'une suite de
# dates (le « ; » coupe aussi les parenthèses : « bihebdomadaire (1er juin 1882-1886 ;
# 12 févr. 1888-1920) ») prend la fréquence du fragment qui le précède.
pla = pla %>%
  mutate(periodnum = freq_options(part),
         .date_seule = is.na(periodnum) & !str_detect(str_remove_all(str_remove_all(str_to_lower(part), "(?<=\\d)er\\b"),
           "\\b(janv|fevr|févr|mars|avr|avril|mai|juin|juil|aout|août|sept|oct|nov|dec|déc)\\b"), "[a-zéèû]")) %>%
  group_by(.fid) %>%
  mutate(periodnum = if_else(.date_seule, zoo::na.locf(periodnum, na.rm = FALSE), periodnum)) %>%
  ungroup() %>%
  select(-.fid, -.date_seule) %>%
  distinct()

# Years written in the frequency statement -> up to three sub-periods
years_fix = fix_rows("frequency_years")
yrs = years_in(pla$part)
hit = match(pla$part, str_trim(years_fix$match))           # MANUAL: fix map, frequency_years keyed on the statement
yrs[!is.na(hit)] = years_fix$value[hit[!is.na(hit)]]
yrs = apply_rewrites(yrs, years_fix)                        # MANUAL: fix map, frequency_years keyed on the years found
y = str_split_fixed(yrs, " ", 6)
n_chr = nchar(yrs)
pla = pla %>%
  mutate(id = row_number(),
         period_parution1 = case_when(n_chr == 0 ~ "",
                                      n_chr == 4 ~ paste0(y[, 1], "-", y[, 1]),
                                      TRUE ~ paste0(y[, 1], "-", y[, 2])),
         period_parution2 = if_else(n_chr < 10, "", paste0(y[, 3], "-", y[, 4])),
         period_parution3 = if_else(n_chr < 20, "", paste0(y[, 5], "-", y[, 6]))) %>%
  select(-part) %>%
  pivot_longer(starts_with("period_parution"), values_to = "period_parution", names_to = NULL) %>%
  distinct() %>%
  group_by(id) %>%
  filter(!(period_parution == "" & any(period_parution != ""))) %>%
  ungroup()

# Start and end of each row: the frequency's own years if any, else the publication dates
pla = pla %>%
  mutate(period = if_else(period_parution != "", period_parution,
                          paste0(coalesce(as.character(debut_parution), ""), "-", coalesce(as.character(fin_parution), ""))),
         start = suppressWarnings(as.numeric(str_split_fixed(period, "-", 3)[, 1])),
         end = suppressWarnings(as.numeric(str_split_fixed(period, "-", 3)[, 2])),
         start = coalesce(start, end)) %>%
  group_by(num_issn, com) %>%
  mutate(end = coalesce(end, suppressWarnings(max(end, na.rm = TRUE)) %>% na_if(-Inf)),
         end = coalesce(end, start)) %>%
  group_by(num_issn) %>%
  mutate(has_freq_period = any(period_parution != "")) %>%
  group_by(num_issn, com) %>%
  arrange(start, end, .by_group = TRUE) %>%
  mutate(max_start = suppressWarnings(max(start, na.rm = TRUE)),
         not_last = is.na(start) | start != max_start,
         # Each row ends the year before the next later start (rows with the same start keep
         # the same period, so that their frequencies are merged below)
         final_end = if_else(not_last, next_later(start) - 1, end),
         # The rows cover the notice's whole period: if none reaches the notice's end, the
         # last one runs on to it, and if none starts at the notice's start, the first one
         # starts there
         notice_end = if (any(is.na(fin_parution))) NA_real_ else max(fin_parution),
         reach = if (any(is.na(final_end))) NA_real_ else max(final_end),
         extend = greater(notice_end, reach) & !not_last &
           final_end == suppressWarnings(max(final_end[!not_last], na.rm = TRUE)),
         final_end = if_else(extend %in% TRUE, notice_end, final_end),
         notice_start = suppressWarnings(min(debut_parution, na.rm = TRUE)),
         first_start = suppressWarnings(min(start, na.rm = TRUE)),
         begin = if_else(start %in% first_start & notice_start < first_start, notice_start, start),
         debut_parution = if_else(has_freq_period, begin, debut_parution),
         fin_parution = if_else(has_freq_period, final_end, fin_parution)) %>%
  ungroup()

# A newspaper that moved is in each town only over that town's own dates
dated = !is.na(pla$town_from) | !is.na(pla$town_to)
pla = pla %>%
  mutate(debut_parution = if_else(!is.na(town_from) & greater(town_from, debut_parution), town_from, debut_parution),
         fin_parution = if_else(!is.na(town_to) & greater(fin_parution, town_to), town_to, fin_parution)) %>%
  filter(!(dated & greater(debut_parution, fin_parution))) %>%
  select(-town_from, -town_to)

## PANEL 1871-1914 #####

pla = pla %>%
  filter(!greater(debut_parution, 1914),
         !greater(1871, fin_parution),
         !is.na(debut_parution))

# PÉRIMÈTRE. On exclut (département INSEE 2023
# de la commune) :
#  - catalogage en cours : Aisne 02, Oise 60, Haute-Savoie 74, Somme 80 ;
#  - prévus, non programmés : Ardèche 07, Loire 42, Bas-Rhin 67, Haut-Rhin 68, Paris 75,
#    Yvelines 78, Essonne 91, Hauts-de-Seine 92, Seine-Saint-Denis 93, Val-de-Marne 94,
#    Val-d'Oise 95 ;
#  - outre-mer 971-976 ;
#  - Moselle 57, annexée de 1871 à 1918 (absente de l'annuaire).
# Drôme 26 et Deux-Sèvres 79 : inventaire incomplet, gardés avec dep_incomplet = 1.
# dep_num est codé comme dans l'annuaire (« 1 », « 20 » pour la Corse).
dep_exclus = c("02", "60", "74", "80",
               "07", "42", "67", "68", "75", "78", "91", "92", "93", "94", "95",
               "971", "972", "973", "974", "975", "976",
               "57")
dep_incomplets = c("26", "79")
n_avant = nrow(pla)
pla = pla %>%
  filter(!(dep %in% dep_exclus)) %>%
  mutate(dep_num = if_else(dep %in% c("2A", "2B"), "20", as.character(suppressWarnings(as.integer(dep)))),
         dep_incomplet = as.numeric(dep %in% dep_incomplets))
message("[P1] lignes de notices hors périmètre retirées : ", n_avant - nrow(pla))

# Same newspaper, commune and dates listed with several frequencies: one row, all frequencies
pla = pla %>%
  group_by(num_issn, com, debut_parution, fin_parution) %>%
  mutate(periodnum = if (n() > 1) comb_freq(periodnum) else periodnum) %>%
  ungroup() %>%
  select(-id) %>%
  distinct()

pla_panel = pla %>%
  mutate(year = Map(function(from, to) {
    from = max(from, 1871)
    to = min(to, 1914, na.rm = TRUE)
    if (from > to) integer(0) else seq(from, to)
  }, debut_parution, fin_parution)) %>%
  unnest_longer(year) %>%
  # We prefer the frequency's own period
  group_by(num_issn, com, year) %>%
  filter(!(period_parution == "" & n() > 1 & any(period_parution != ""))) %>%
  ungroup() %>%
  drop_seine_maritime_copy() %>%                                # MANUAL
  # A one-year period shadowing another
  group_by(num_issn, com, year) %>%
  filter(!(period_parution != "" & n() == 2 & start == end)) %>%
  mutate(periodnum = if (n() > 1) comb_freq(periodnum) else periodnum) %>%
  ungroup() %>%
  select(-c(period_parution, period, start, end, has_freq_period, max_start, not_last, final_end, notice_end, reach, extend, notice_start, first_start, begin,
            periode_parution, debut_parution, fin_parution, frequence_parution)) %>%
  distinct()

# Weights: a newspaper in several communes counts once.

pla_panel = pla_panel %>%
  group_by(num_issn, year) %>%
  mutate(weight_city = 1 / n()) %>%
  ungroup() %>%
  select(year, com, libelle_bnf, dep_num, dep_incomplet, num_issn, titre_brut, titre, sous_titre_brut, sous_titre,
         fondation, format, numerisation_liens, frequence_parution_original, periodnum,
         all_of(pol_cols), political, non_political, neutral, all_of(web_cols), weight_city) %>%
  arrange(num_issn, com, year)

# NOMS EN ANGLAIS. Les noms internes du script ne changent pas : seul le fichier de sortie
# est renommé. department_code_bnf : département de la notice BnF (« 1 », « 20 » pour la
# Corse), distinct de department_code_2014 (INSEE). d_dept_incomplete_PLA : même nom que
# dans l'annuaire.
names_en = c(founding_year = "fondation", d_political = "political", department_code_bnf = "dep_num", d_dept_incomplete_PLA = "dep_incomplet", weight_mun = "weight_city",
             title_raw = "titre_brut", title_clean = "titre", subtitle_raw = "sous_titre_brut", subtitle_clean = "sous_titre",
             digitized_link = "numerisation_liens", frequency_raw = "frequence_parution_original",
             frequency_days = "periodnum",
             pol_republican = "republican_pol", pol_centrist = "centrist_pol", pol_socialist = "socialist_pol",
             pol_conservative = "conservative_pol", pol_monarchist = "monarchist_pol",
             pol_bonapartist = "bonapartist_pol", pol_legitimist = "legitimist_pol",
             pol_orleanist = "orleanist_pol", pol_nationalist = "nationalist_pol",
             bnf_pol_anarchist = "news_anar_web", bnf_pol_anticlerical = "news_anti_web",
             bnf_pol_bonapartist = "news_bona_web", bnf_pol_communist = "news_comm_web",
             bnf_pol_conservative = "news_cons_web", bnf_pol_democrat = "news_demo_web",
             bnf_pol_legitimist = "news_mona_web", bnf_pol_nationalist = "news_nati_web",
             bnf_pol_orleanist = "news_orle_web", bnf_pol_radical = "news_radi_web",
             bnf_pol_republican = "news_repu_web", bnf_pol_socialist = "news_soci_web",
             bnf_lang_german = "news_germ_web", bnf_lang_english = "news_engl_web", bnf_lang_basque = "news_basq_web",
             bnf_lang_breton = "news_bret_web", bnf_lang_corsican = "news_cors_web", bnf_lang_spanish = "news_span_web",
             bnf_lang_italian = "news_ital_web", bnf_lang_oil_dialect = "news_oill_web",
             bnf_lang_occitan = "news_occi_web", bnf_lang_polish = "news_poli_web",
             bnf_theme_agriculture = "news_agri_web", bnf_theme_veterans = "news_vete_web",
             bnf_theme_catholic = "news_cath_web", bnf_theme_protestant = "news_prot_web",
             bnf_theme_women = "news_wome_web", bnf_theme_satire = "news_humo_web",
             bnf_theme_illustrated = "news_illu_web", bnf_theme_real_estate = "news_real_web",
             bnf_theme_workers = "news_work_web", bnf_theme_regional_diaspora = "news_regi_web",
             bnf_theme_entertainment = "news_arts_web", bnf_theme_unions = "news_unio_web",
             bnf_theme_tourism_spa = "news_tour_web", bnf_theme_wine = "news_wine_web")
stopifnot(all(names_en %in% names(pla_panel)))
pla_panel = pla_panel %>% rename(all_of(names_en))

# NIVEAUX ADMINISTRATIFS DE LA COMMUNE, COG 2014 (même bloc que dans 1b_fnd_cleanup.R). À partir de com, dans comsimp2014 :
#   canton_code_2014         DEP + CT (« 0110 ») ; NA pour une commune répartie entre
#                            plusieurs cantons (CT 98 / 99 : Lyon, Marseille, Rouen…),
#                            repérée par d_canton_multi_2014 = 1
#   arrondissement_code_2014 DEP + AR (« 012 »)
#   department_code_2014     DEP (« 01 », « 2A ») ; department_code_bnf (« 1 », « 20 ») ne change pas
#   region_code_2014, region_name_2014   les 22 régions de 2014 (avant la réforme de 2016)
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
n_avant = nrow(pla_panel)
pla_panel = pla_panel %>% left_join(cog14, by = "com")
stopifnot(nrow(pla_panel) == n_avant)
message("[P7] lignes sans niveaux 2014 (commune absente du COG 2014) : ", sum(is.na(pla_panel$department_code_2014)))

# TABLE DES COMMUNES 2014 : les niveaux administratifs ci-dessus ne sont pas dans les deux
# bases (qui ne gardent que com_2014, libelle_2014, department_code_2014) mais dans une
# table à part, une ligne par commune du COG 2014, clé com_2014. Écrite ici seulement (le
# même bloc de 1b_fnd_cleanup.R donne la même table).
write.csv(cog14 %>% rename(com_2014 = com) %>% arrange(com_2014),
          file = paste0(wd_path, "/data/3_final_data/communes_2014.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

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
# titre seul (geo_scope1, geo_scope2) ; titre + sous-titre (geo_scope1_st, geo_scope2_st)
.g = geo_scopes(pla_panel$title_raw, pla_panel$com, pla_panel$department_code_bnf, pla_panel$year)
.gst = geo_scopes(paste(pla_panel$title_raw, ifelse(is.na(pla_panel$subtitle_raw), "", pla_panel$subtitle_raw)),
                  pla_panel$com, pla_panel$department_code_bnf, pla_panel$year)
pla_panel = pla_panel %>% mutate(geo_scope1 = .g$geo_scope1, geo_scope1_st = .gst$geo_scope1,
                                 geo_scope2 = .g$geo_scope2, geo_scope2_st = .gst$geo_scope2)
message("[P13] geo_scope2 (titre) : ", paste(names(table(.g$geo_scope2)), table(.g$geo_scope2), collapse = " ; "))

# CATÉGORIES EN CHAÎNES : chaque série d'indicatrices devient
# une chaîne qui liste, dans l'ordre des colonnes, les catégories de la ligne
# (« republican; centrist »), "" si aucune. d_political n'est pas gardé : pol_categories
# n'est rempli que pour une ligne politique, donc pol_categories == "" <=> d_political FALSE
# ou NA (les journaux « non politiques » qui avaient un courant restent non politiques).
cat_string <- function(df, cols) {
  # la catégorie sans le préfixe de sa série (« pol_republican » -> « republican »)
  m = sapply(cols, function(v) ifelse(as.character(df[[v]]) %in% c("TRUE", "1"), sub("^(bnf_)?(pol|theme|lang|spe)_", "", v), ""))
  if (is.null(dim(m))) m = matrix(m, nrow = 1)
  out = apply(m, 1, function(r) paste(r[r != ""], collapse = "; "))
  if (length(out) == 0) character(0) else out
}
pol_en = c("pol_republican", "pol_centrist", "pol_socialist", "pol_conservative", "pol_monarchist",
           "pol_bonapartist", "pol_legitimist", "pol_orleanist", "pol_nationalist")
stopifnot(!any(pla_panel$d_political %in% TRUE & !apply(pla_panel[pol_en] == TRUE, 1, any, na.rm = TRUE)))
pla_panel = pla_panel %>%
  # « non_political » et « neutral » sont exclusifs : écrits seuls
  mutate(pol_categories = ifelse(non_political %in% TRUE, "non_political",
                          ifelse(neutral %in% TRUE, "neutral",
                          ifelse(d_political %in% TRUE, cat_string(pla_panel, pol_en), ""))),
         bnf_pol_categories = cat_string(pla_panel, grep("^bnf_pol_", names(pla_panel), value = TRUE)),
         bnf_theme_categories = cat_string(pla_panel, grep("^bnf_theme_", names(pla_panel), value = TRUE)),
         bnf_lang_categories = cat_string(pla_panel, grep("^bnf_lang_", names(pla_panel), value = TRUE))) %>%
  # com -> com_2014 ; les autres niveaux 2014 sont dans communes_2014.csv ;
  # les variables géo en tête des variables catégoriques
  select(year, com_2014 = com, libelle_2014, department_code_2014, libelle_bnf, department_code_bnf,
         d_dept_incomplete_PLA, weight_mun, num_issn, digitized_link, title_raw, title_clean, subtitle_raw,
         subtitle_clean, founding_year, format, frequency_raw, frequency_days,
         geo_scope1, geo_scope1_st, geo_scope2, geo_scope2_st, pol_categories,
         bnf_pol_categories, bnf_theme_categories, bnf_lang_categories)
# IDENTIFIANT D'OBSERVATION, en première colonne, comme
# newspaper_year_id dans l'annuaire : « num_issn_com_2014_year » (« 2100-8388_54528_1904 »).
# Construit à partir des valeurs, pas d'un numéro de ligne : il reste le même d'une
# exécution à l'autre. Clé de crosswalk_fnd_pla.csv et pla_mun_weights.csv.
# nom préfixé par la base, en majuscules : PLA_newspaper_mun_year_id (FND_newspaper_year_id
# dans l'annuaire)
pla_panel = pla_panel %>%
  mutate(PLA_newspaper_mun_year_id = paste(num_issn, com_2014, year, sep = "_"), .before = 1)
stopifnot(!anyDuplicated(pla_panel$PLA_newspaper_mun_year_id))
message("[P9] lignes politiques : ", sum(!pla_panel$pol_categories %in% c("", "non_political", "neutral")),
        " ; non_political : ", sum(pla_panel$pol_categories == "non_political"),
        " ; neutral : ", sum(pla_panel$pol_categories == "neutral"), " ; colonnes : ", ncol(pla_panel))

# SAVE #####

write.csv(pla_panel,
          file = paste0(wd_path, "/data/3_final_data/pla_clean.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

