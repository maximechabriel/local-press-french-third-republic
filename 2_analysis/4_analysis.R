
# 4. ANALYSE : figures et tables du papier.
# Entrées :
#   FND  data/3_final_data/fnd_clean.csv        (1b_fnd_cleanup.R)
#   PLA data/3_final_data/pla_clean.csv             (1a_pla_cleanup.R)
#   crosswalk_fnd_pla.csv, pla_mun_weights.csv (2_matching_fnd_pla.R)
#   communes_2014.csv                               (1a_pla_cleanup.R)
#   data/3_final_data/controls/control_dataset.csv  (1c_controls_cleanup.R)
# Sorties : figures (PNG) dans 2_analysis/production/figures/,
#           tables (LaTeX) dans 2_analysis/production/tables/.
# Lancé par 0_main.R, en dernier.

fig_dir = "2_analysis/production/figures/"
tab_dir = "2_analysis/production/tables/"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)

# TRUE : les journaux de la PLA qui ne sont pas reliés
# à l'annuaire s'ajoutent aux journaux de l'annuaire (orientation politique de la PLA,
# pas de spécialité). FALSE : annuaire seul.
include_pla_only = TRUE

# DATA #####

rd = function(f) read.csv(paste0("data/3_final_data/", f), colClasses = "character", fileEncoding = "UTF-8")
fnd = rd("fnd_clean.csv")
pla = rd("pla_clean.csv")
crosswalk = rd("crosswalk_fnd_pla.csv")
pla_weights = rd("pla_mun_weights.csv")
communes = rd("communes_2014.csv") %>%
  select(com_2014, arrondissement_code_2014, department_code_2014)

all_years = 1870:1915
election_years = c(1876, 1881, 1889, 1893, 1898, 1902, 1906, 1910, 1914)
convenient_years1 = c(1881, 1886, 1891, 1906)
convenient_years2 = c(1881, 1886, 1893, 1906)
# années de l'annuaire : celles de la FND, après 1879
annuaire_years = fnd %>%
  filter(as.integer(year) > 1879) %>%
  pull(year) %>% unique() %>% as.integer() %>% sort()
dep_missing_pla = c("26", "79", "02", "60", "74", "80", "07", "42", "67", "68", "75", "78", "91", "93", "94", "95")
dep_missing_historical = c("57", "67", "68", # Alsace-Moselle
                           "75", "92", "93", "94") # Paris
dep_missing = c(dep_missing_pla, dep_missing_historical)
# Alsace-Moselle (allemande de 1871 à 1918) : retirée de toutes les cartes, frontières comprises
dep_alsace_moselle = c("57", "67", "68")

# Figure C.1 : départements couverts par la PLA (PLA_departement_map.png). Hors
# échantillon : départements de dep_missing, comme dans toutes les analyses ; cela comprend
# ceux que la PLA ne couvre pas ou mal (dep_missing_pla), l'Alsace-Moselle et la région
# parisienne.
# départements à l'inventaire incomplet dans la PLA (Drôme, Deux-Sèvres) : hors échantillon
# eux aussi, mais d'une couleur à part
dep_incomplete_pla = pla %>% filter(d_dept_incomplete_PLA == "1") %>%
  distinct(dep = substr(com_2014, 1, 2)) %>% pull(dep)
dep_map = st_read("data/1_raw_data/INSEE_administrative/shapefiles/departements-20140306-100m/departements-20140306-100m.shp",
                  quiet = TRUE) %>%
  filter(nchar(code_insee) == 2, !code_insee %in% dep_alsace_moselle) %>%
  mutate(sample = factor(case_when(code_insee %in% dep_incomplete_pla ~ "Incomplete inventory",
                                   code_insee %in% dep_missing ~ "Out sample",
                                   TRUE ~ "In sample"),
                         levels = c("Out sample", "Incomplete inventory", "In sample")))
# bleu, gris clair, petite légende en bas ; Corse incluse
p = ggplot(dep_map) +
  geom_sf(aes(fill = sample), color = "white", linewidth = 0.15) +
  scale_fill_manual(values = c("Out sample" = "gray85", "Incomplete inventory" = "#AFC0DC",
                               "In sample" = "#5A78AD"), name = NULL) +
  guides(fill = guide_legend(nrow = 1, keywidth = unit(1.4, "lines"), keyheight = unit(1.4, "lines"))) +
  theme_void(base_size = 12) +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 13, color = "gray25"),
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(5, 5, 5, 5))
ggsave(filename = paste0(fig_dir, "PLA_departement_map.png"),
       plot = p, width = 6, height = 6.5, dpi = 300, bg = "white")

# nombre de journaux par source et par année : journaux distincts de chaque base
# (newspaper_id pour la FND, num_issn pour la PLA).
count_series = bind_rows(
  fnd %>% distinct(year, year_edition, id = newspaper_id) %>%
    # éditeur de l'annuaire, d'après l'année d'édition (la FND n'a pas de variable
    # d'éditeur) : Mermet jusqu'à l'édition
    # 1891, Avenel de 1892 à 1905, Bluysen à partir de 1906
    mutate(match_titre = case_when(as.integer(year_edition) <= 1891 ~ "FND (Mermet)",
                                   as.integer(year_edition) <= 1905 ~ "FND (Avenel)",
                                   TRUE ~ "FND (Bluysen)")),
  pla %>% distinct(year, id = num_issn) %>% mutate(match_titre = "PLA")) %>%
  mutate(year = as.integer(year)) %>%
  filter(year %in% all_years) %>%
  count(match_titre, year, name = "count") %>%
  mutate(match_titre = factor(match_titre, levels = c("PLA", "FND (Mermet)", "FND (Avenel)", "FND (Bluysen)")))
# Événements : traits gris fins, étiquettes horizontales en haut, sur deux rangées
# alternées pour qu'elles ne se chevauchent pas.
events = data.frame(
  x = c(1871, 1877, 1881, 1888, 1895, 1901, 1905, 1914),
  label = c("Année terrible", "16 May crisis", "Press law", "Boulanger crisis",
            "Dreyfus affair", "Law on associations", "Church-State separation", "WWI"),
  row = c(1, 2, 1, 2, 1, 2, 1, 2))
y_top = ceiling(max(count_series$count) / 500) * 500 + 300
events = events %>% mutate(y_lab = ifelse(row == 1, y_top + 350, y_top))
src_colors = c("PLA" = "#C9822B", "FND (Mermet)" = "#8DB6E2",
               "FND (Avenel)" = "#4A80C4", "FND (Bluysen)" = "#163F7E")
# étiquettes directes : PLA en bout de série, chaque éditeur de la FND à son point haut
# (Mermet à son premier point, sous la PLA ; Avenel au pic de 1893, loin du raccord gris)
direct_labels = bind_rows(
  count_series %>% filter(match_titre == "PLA") %>% slice_max(year, n = 1) %>%
    mutate(lab = "PLA", hj = 0, dx = 0.6, dy = 0),
  count_series %>% filter(match_titre == "FND (Mermet)") %>% slice_min(year, n = 1) %>%
    mutate(lab = "FND, Mermet", hj = 0, dx = 0.7, dy = -60),
  count_series %>% filter(match_titre == "FND (Avenel)", year == 1893) %>%
    mutate(lab = "FND, Avenel", hj = 0.5, dx = 0, dy = 230),
  count_series %>% filter(match_titre == "FND (Bluysen)") %>% slice_max(count, n = 1) %>%
    mutate(lab = "FND, Bluysen", hj = 0, dx = 0.4, dy = 0))
p = ggplot(count_series, aes(x = year, y = count, color = match_titre)) +
  geom_segment(data = events, aes(x = x, xend = x, y = -Inf, yend = y_lab - 170),
               inherit.aes = FALSE, color = "gray60", linewidth = 0.4, linetype = "22") +
  geom_text(data = events, aes(x = x, y = y_lab, label = label), inherit.aes = FALSE,
            color = "gray25", size = 3.4) +
  # trait gris pointillé qui relie les éditeurs successifs de l'annuaire
  geom_line(data = count_series %>% filter(match_titre != "PLA"), aes(group = 1),
            color = "gray70", linewidth = 0.8, linetype = "dashed") +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_text(data = direct_labels, aes(x = year + dx, y = count + dy, label = lab, hjust = hj),
            size = 3.8, fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = src_colors, guide = "none") +
  scale_x_continuous(breaks = seq(1870, 1915, 5), expand = expansion(add = c(1, 4))) +
  scale_y_continuous(labels = scales::label_comma(), breaks = seq(0, y_top, 1000),
                     expand = expansion(mult = c(0, 0.02))) +
  expand_limits(y = c(0, y_top + 350)) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = "Number of newspapers listed in the source",
       caption = "Dashed gray segments link successive editors of the Annuaire (FND).") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text = element_text(color = "gray30"),
    axis.title.y = element_text(margin = margin(r = 8)),
    axis.ticks.x = element_line(color = "gray60"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray90"),
    plot.caption = element_text(color = "gray40", size = 10, hjust = 0),
    plot.caption.position = "plot",
    plot.margin = margin(15, 15, 10, 10))
ggsave(filename = paste0(fig_dir, "count_series.png"),
       plot = p, width = 10, height = 6.5, dpi = 300)

# Entrées et sorties de la PLA, sous forme de solde. Entrée en t : journal présent en t,
# absent en t-1. Sortie en t : journal présent en t-1, absent en t. Ainsi entrées - sorties
# = variation du stock entre t-1 et t. Pas de flux la première année.
# Barre de l'année t : partie grise = min(entrées, sorties) (flux compensé) ; au-dessus,
# en bleu l'excédent des entrées (croissance nette), en rouge celui des sorties (déclin net).
# Hauteur totale = max(entrées, sorties).
pla_ids = pla %>% distinct(year, id = num_issn) %>%
  mutate(year = as.integer(year)) %>% filter(year %in% all_years)
pla_flows = pla_ids %>%
  left_join(pla_ids %>% transmute(year = year + 1L, id, in_prev = TRUE), by = c("year", "id")) %>%
  group_by(year) %>%
  summarise(entries = sum(is.na(in_prev)), .groups = "drop") %>%
  left_join(pla_ids %>%
              left_join(pla_ids %>% transmute(year = year - 1L, id, in_next = TRUE),
                        by = c("year", "id")) %>%
              group_by(year = year + 1L) %>%
              summarise(exits = sum(is.na(in_next)), .groups = "drop"),
            by = "year") %>%
  filter(year > min(year), year <= max(pla_ids$year)) %>%
  mutate(`Balanced flow` = pmin(entries, exits),
         `Net growth` = pmax(entries - exits, 0),
         `Net decline` = pmax(exits - entries, 0)) %>%
  tidyr::pivot_longer(c(`Balanced flow`, `Net growth`, `Net decline`),
                      names_to = "type", values_to = "n") %>%
  mutate(type = factor(type, levels = c("Net growth", "Net decline", "Balanced flow")))
y_lim = ceiling(max(pla_flows %>% group_by(year) %>% summarise(h = sum(n)) %>% pull(h)) / 100) * 100 + 50
ev = events %>% mutate(y_lab = ifelse(row == 1, y_lim + 60, y_lim))
p = ggplot(pla_flows, aes(x = year, y = n, fill = type)) +
  geom_segment(data = ev, aes(x = x, xend = x, y = -Inf, yend = y_lab - 30),
               inherit.aes = FALSE, color = "gray60", linewidth = 0.4, linetype = "22") +
  geom_text(data = ev, aes(x = x, y = y_lab, label = label), inherit.aes = FALSE,
            color = "gray25", size = 3.4) +
  # empilement : gris en bas, excédent au-dessus
  geom_col(width = 0.75, position = position_stack(reverse = FALSE)) +
  scale_fill_manual(values = c("Net growth" = "#4682B4", "Net decline" = "#FF6347",
                               "Balanced flow" = "gray80")) +
  scale_x_continuous(breaks = seq(1870, 1915, 5), expand = expansion(add = 1)) +
  scale_y_continuous(labels = scales::label_comma(), breaks = seq(0, y_lim, 100),
                     expand = expansion(mult = c(0, 0.02))) +
  coord_cartesian(ylim = c(0, y_lim + 60), clip = "off") +
  labs(x = NULL, y = "Number of newspapers (PLA)", fill = NULL) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(color = "gray30"),
    axis.title.y = element_text(margin = margin(r = 8)),
    axis.ticks.x = element_line(color = "gray60"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray90"),
    plot.margin = margin(15, 15, 10, 10))
ggsave(filename = paste0(fig_dir, "PLA_entries_exits.png"),
       plot = p, width = 10, height = 6.5, dpi = 300)

# Même graphique pour la FND (journaux = newspaper_id). Comme le panel tolère des éditions
# sautées, on ne compte pas la présence d'une année sur l'autre mais la vie du journal :
# entrée en t = première année où il figure ; sortie en t = il figure pour la dernière fois
# l'année disponible précédant t. Années disponibles seulement (pas de 1901, 1903, 1905) :
# les barres de 1902, 1904 et 1906 couvrent donc deux ans. Pas de flux la première année.
fnd_years = sort(unique(as.integer(fnd$year)))
fnd_life = fnd %>% distinct(id = newspaper_id, year = as.integer(year)) %>%
  group_by(id) %>% summarise(first = min(year), last = max(year), .groups = "drop")
fnd_flows = tibble(year = fnd_years, prev_year = lag(fnd_years)) %>%
  filter(!is.na(prev_year)) %>%
  left_join(fnd_life %>% count(year = first, name = "entries"), by = "year") %>%
  left_join(fnd_life %>% count(prev_year = last, name = "exits"), by = "prev_year") %>%
  mutate(across(c(entries, exits), ~ coalesce(.x, 0L)),
         `Balanced flow` = pmin(entries, exits),
         `Net growth` = pmax(entries - exits, 0),
         `Net decline` = pmax(exits - entries, 0)) %>%
  tidyr::pivot_longer(c(`Balanced flow`, `Net growth`, `Net decline`),
                      names_to = "type", values_to = "n") %>%
  mutate(type = factor(type, levels = c("Net growth", "Net decline", "Balanced flow")))
y_lim = ceiling(max(fnd_flows %>% group_by(year) %>% summarise(h = sum(n)) %>% pull(h)) / 100) * 100 + 50
ev = events %>% mutate(y_lab = ifelse(row == 1, y_lim + 150, y_lim))
p = ggplot(fnd_flows, aes(x = year, y = n, fill = type)) +
  geom_segment(data = ev, aes(x = x, xend = x, y = -Inf, yend = y_lab - 70),
               inherit.aes = FALSE, color = "gray60", linewidth = 0.4, linetype = "22") +
  geom_text(data = ev, aes(x = x, y = y_lab, label = label), inherit.aes = FALSE,
            color = "gray25", size = 3.4) +
  geom_col(width = 0.75) +
  scale_fill_manual(values = c("Net growth" = "#4682B4", "Net decline" = "#FF6347",
                               "Balanced flow" = "gray80")) +
  scale_x_continuous(breaks = seq(1870, 1915, 5), limits = c(1869.5, 1915.5),
                     expand = expansion(add = 0.5)) +
  scale_y_continuous(labels = scales::label_comma(), breaks = seq(0, y_lim, 200),
                     expand = expansion(mult = c(0, 0.02))) +
  coord_cartesian(ylim = c(0, y_lim + 150), clip = "off") +
  labs(x = NULL, y = "Number of newspapers (FND)", fill = NULL,
       caption = "No directory for 1901, 1903 and 1905: the 1902, 1904 and 1906 bars cover two years.") +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(color = "gray30"),
    axis.title.y = element_text(margin = margin(r = 8)),
    axis.ticks.x = element_line(color = "gray60"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray90"),
    plot.caption = element_text(color = "gray40", size = 10, hjust = 0),
    plot.caption.position = "plot",
    plot.margin = margin(15, 15, 10, 10))
ggsave(filename = paste0(fig_dir, "fnd_entries_exits.png"),
       plot = p, width = 10, height = 6.5, dpi = 300)

# Fréquence de publication (frequency_days : nombre de jours entre deux numéros). Une
# observation = un journal x année (newspaper_id pour la FND, num_issn pour la PLA).
# PLA : quand plusieurs fréquences sont données (« 3.5;7 »), chaque valeur compte avec un
# poids 1/k (k valeurs). NA exclus.
freq_obs = bind_rows(
  fnd %>% distinct(year, id = newspaper_id, frequency_days) %>% mutate(source = "FND"),
  pla %>% distinct(year, id = num_issn, frequency_days) %>% mutate(source = "PLA")) %>%
  filter(!is.na(frequency_days), frequency_days != "") %>%
  mutate(year = as.integer(year)) %>%
  filter(year %in% all_years) %>%
  tidyr::separate_rows(frequency_days, sep = ";") %>%
  mutate(frequency_days = as.numeric(frequency_days)) %>%
  group_by(source, year, id) %>% mutate(w = 1 / n()) %>% ungroup()

# Moyenne des logs de frequency_days (moyenne arithmétique de log(jours), ramenée en jours
# par exp : moyenne géométrique), par année et par base, sur freq_obs. Axe Y en jours,
# sur échelle log.
freq_log = freq_obs %>%
  group_by(source, year) %>%
  summarise(geo_days = exp(weighted.mean(log(frequency_days), w)), .groups = "drop") %>%
  mutate(source = factor(source, levels = c("PLA", "FND")))
y_lo = 3; y_hi = 16
ev = events %>% mutate(y_lab = ifelse(row == 1, y_hi * 1.12, y_hi))
log_labels = freq_log %>% group_by(source) %>% slice_max(year, n = 1) %>% ungroup() %>%
  mutate(dy = ifelse(source == "PLA", 1.06, 0.94))
p = ggplot(freq_log, aes(x = year, y = geo_days, color = source)) +
  geom_segment(data = ev, aes(x = x, xend = x, y = y_lo, yend = y_lab / 1.05),
               inherit.aes = FALSE, color = "gray60", linewidth = 0.4, linetype = "22") +
  geom_text(data = ev, aes(x = x, y = y_lab, label = label), inherit.aes = FALSE,
            color = "gray25", size = 3.4) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_text(data = log_labels, aes(x = year + 0.6, y = geo_days * dy, label = source),
            hjust = 0, size = 4, fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = c("PLA" = "#C9822B", "FND" = "#4A80C4"), guide = "none") +
  scale_x_continuous(breaks = seq(1870, 1915, 5), expand = expansion(add = c(1, 4))) +
  scale_y_log10(breaks = c(3, 3.5, 5, 7, 10, 15),
                labels = c("3", "3.5", "5", "7\n(weekly)", "10", "15")) +
  coord_cartesian(ylim = c(y_lo, y_hi * 1.12), clip = "off") +
  labs(x = NULL, y = "Days between two issues (geometric mean, log scale)") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text = element_text(color = "gray30"),
    axis.title.y = element_text(margin = margin(r = 8)),
    axis.ticks.x = element_line(color = "gray60"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray90"),
    plot.margin = margin(15, 15, 10, 10))
ggsave(filename = paste0(fig_dir, "frequency_series_log.png"),
       plot = p, width = 10, height = 6.5, dpi = 300)

# Parts des classes de fréquence par année, PLA seule (mêmes observations et mêmes poids,
# freq_obs).
freq_classes = c("Daily", "Multi-weekly", "Weekly", "Multi-monthly", "Monthly", "Less than monthly")
freq_share = freq_obs %>%
  filter(source == "PLA") %>%
  mutate(class = cut(frequency_days, c(0, 1, 6.99, 7, 30.49, 30.5, Inf), labels = freq_classes)) %>%
  group_by(year, class) %>% summarise(s = sum(w), .groups = "drop") %>%
  tidyr::complete(year, class, fill = list(s = 0)) %>%
  group_by(year) %>% mutate(share = s / sum(s)) %>% ungroup() %>%
  mutate(class = factor(class, levels = rev(freq_classes)))
freq_pal = c("Daily" = "#1B3A5C", "Multi-weekly" = "#2F6690", "Weekly" = "#5FA8D3",
             "Multi-monthly" = "#A8D5BA", "Monthly" = "#E9C46A", "Less than monthly" = "#E07A5F")
p = ggplot(freq_share, aes(x = year, y = share, fill = class)) +
  geom_area(color = "white", linewidth = 0.25) +
  scale_fill_manual(values = freq_pal, breaks = freq_classes) +
  scale_x_continuous(breaks = c(1871, seq(1875, 1910, 5), 1914), expand = expansion(add = 0.5)) +
  scale_y_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = 0)) +
  coord_cartesian(xlim = c(1871, 1914)) +
  labs(x = NULL, y = "Share of newspapers (PLA)", fill = NULL) +
  guides(fill = guide_legend(nrow = 1)) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 11),
    axis.text = element_text(color = "gray30"),
    axis.ticks.x = element_line(color = "gray60"),
    panel.grid = element_blank(),
    plot.margin = margin(15, 15, 10, 10))
ggsave(filename = paste0(fig_dir, "frequency_shares.png"),
       plot = p, width = 10, height = 6.5, dpi = 300)

# Prix de la FND (francs) : abonnement annuel dans le département (price_subscription1),
# hors du département (price_subscription2), prix au numéro (price_issue). Moyenne et
# médiane par année, une observation = un journal x année avec un prix renseigné.
# Figure : abonnements seulement (price_series garde le prix au numéro, utilisé ailleurs). Points creux : moins de 200 prix renseignés cette
# année-là (abonnement hors du département en 1879 et 1881).
price_series = fnd %>%
  distinct(year, newspaper_id, price_subscription1, price_subscription2, price_issue) %>%
  mutate(year = as.integer(year), across(starts_with("price"), as.numeric)) %>%
  filter(year %in% all_years) %>%
  tidyr::pivot_longer(starts_with("price"), names_to = "var", values_to = "price") %>%
  filter(!is.na(price)) %>%
  group_by(var, year) %>%
  summarise(Mean = mean(price), Median = median(price), n = n(), .groups = "drop") %>%
  tidyr::pivot_longer(c(Mean, Median), names_to = "stat", values_to = "value") %>%
  mutate(series = recode(var, price_subscription1 = "Subscription, in the department",
                         price_subscription2 = "Subscription, outside the department",
                         price_issue = "Single issue"),
         panel = factor(ifelse(var == "price_issue", "Price of a single issue (francs)",
                               "Annual subscription (francs)"),
                        levels = c("Annual subscription (francs)", "Price of a single issue (francs)")))
price_pal = c("Subscription, in the department" = "#2F6690",
              "Subscription, outside the department" = "#B5523B")
price_sub = price_series %>% filter(var != "price_issue")
p = ggplot(price_sub, aes(x = year, y = value, color = series, linetype = stat)) +
  geom_line(linewidth = 1.1) +
  geom_point(data = price_sub %>% filter(stat == "Mean", n >= 200), size = 1.6, show.legend = FALSE) +
  geom_point(data = price_sub %>% filter(stat == "Mean", n < 200), size = 2, shape = 21,
             fill = "white", stroke = 1, show.legend = FALSE) +
  scale_color_manual(values = price_pal, breaks = names(price_pal)) +
  scale_linetype_manual(values = c("Mean" = "solid", "Median" = "42")) +
  scale_x_continuous(breaks = seq(1880, 1915, 5), expand = expansion(add = 1)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Annual subscription (francs)", color = NULL, linetype = NULL,
       caption = "Hollow points: fewer than 200 newspapers with a price that year.") +
  guides(color = guide_legend(order = 1, nrow = 1, override.aes = list(linewidth = 1.4)),
         linetype = guide_legend(order = 2, override.aes = list(color = "gray30"))) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(0, "pt"),
    legend.text = element_text(size = 11), legend.key.width = unit(1.6, "lines"),
    axis.text = element_text(color = "gray30"),
    axis.title.y = element_text(margin = margin(r = 8)),
    axis.ticks.x = element_line(color = "gray60"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray90"),
    plot.caption = element_text(color = "gray40", size = 10, hjust = 0),
    plot.caption.position = "plot",
    plot.margin = margin(15, 15, 10, 10))
ggsave(filename = paste0(fig_dir, "price_series.png"),
       plot = p, width = 10, height = 6, dpi = 300)

# Prix au numéro de la FND : répartition des valeurs (une observation = un journal x année
# avec un prix au numéro renseigné). Six valeurs les plus fréquentes, le reste en « Others ».
pie_levels = c("0.05", "0.10", "0.15", "0.20", "0.25", "0.50", "Others")
price_issue_pie = fnd %>%
  distinct(year, newspaper_id, price_issue) %>%
  mutate(year = as.integer(year), price = as.numeric(price_issue)) %>%
  filter(year %in% all_years, !is.na(price)) %>%
  mutate(value = ifelse(round(price, 2) %in% c(0.05, 0.10, 0.15, 0.20, 0.25, 0.50),
                        sprintf("%.2f", price), "Others"),
         value = factor(value, levels = pie_levels)) %>%
  count(value) %>%
  mutate(share = n / sum(n),
         lab = paste0(scales::percent(share, accuracy = 0.1)))
pie_pal = c("0.05" = "#1B4332", "0.10" = "#2D6A4F", "0.15" = "#40916C", "0.20" = "#74C69D",
            "0.25" = "#95D5B2", "0.50" = "#B7E4C7", "Others" = "gray80")
p = ggplot(price_issue_pie, aes(x = 1, y = share, fill = value)) +
  geom_col(width = 1, color = "white", linewidth = 0.6) +
  # étiquettes dans les parts assez grandes, à l'extérieur pour les petites
  # (toutes les parts dans chaque couche, étiquette vide sinon, pour que l'empilement tombe juste)
  geom_text(aes(group = value, label = ifelse(share >= 0.05, lab, ""),
                color = ifelse(value == "Others", "gray25", "white")),
            position = position_stack(vjust = 0.5), size = 5, fontface = "bold") +
  scale_color_identity() +
  geom_text(aes(x = 1.62, label = ifelse(share < 0.05, lab, "")),
            position = position_stack(vjust = 0.5), color = "gray25", size = 4) +
  coord_polar(theta = "y", direction = -1, clip = "off") +
  scale_fill_manual(values = pie_pal, breaks = pie_levels,
                    labels = c(paste(pie_levels[-7], "F"), "Others"),
                    name = "Price of a single issue (francs)") +
  guides(fill = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5)) +
  theme_void(base_size = 14) +
  theme(legend.position = "bottom",
        legend.title = element_text(size = 12, color = "gray25"),
        legend.text = element_text(size = 11, color = "gray25"),
        plot.margin = margin(15, 15, 10, 15))
ggsave(filename = paste0(fig_dir, "price_issue_pie.png"),
       plot = p, width = 7, height = 7, dpi = 300, bg = "white")

# Tableau D.1 : prix de l'abonnement annuel dans le département (price_subscription1, FND,
# francs) par année : moyenne, médiane, écart-type, max et nombre de journaux avec un prix.
# Une observation = un journal x année. Ligne « Total » : toutes les observations ensemble.
sub_obs = fnd %>%
  distinct(year, newspaper_id, price_subscription1) %>%
  mutate(year = as.integer(year), price = as.numeric(price_subscription1)) %>%
  filter(year %in% all_years, !is.na(price))
sub_stats = function(d) d %>% summarise(Mean = mean(price), Median = median(price),
                                        SD = sd(price), Max = max(price), N = n())
sub_tab = bind_rows(sub_obs %>% group_by(year) %>% sub_stats() %>% mutate(year = as.character(year)),
                    sub_obs %>% sub_stats() %>% mutate(year = "Total"))
sub_rows = with(sub_tab, sprintf("%-12s&%12.2f&%12.2f&%12.2f&%12s&%12s\\\\", year, Mean, Median, SD,
                                 format(round(Max), big.mark = ",", trim = TRUE),
                                 format(N, big.mark = ",", trim = TRUE)))
tex_con = file(paste0(tab_dir, "subscription_price_table.tex"), open = "w", encoding = "UTF-8")
writeLines(c(
  "\\begin{table}[!htbp]\\centering",
  "\\def\\sym#1{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
  "\\caption{Annual Newspaper Subscription Prices over the Period}",
  "\\small",
  "\\begin{threeparttable}",
  "\\begin{tabular}{l*{1}{ccccc}}",
  "\\toprule",
  "            &        Mean&      Median&   Std. Dev.&         Max&           N\\\\",
  "\\label{tab:subscription-prices}",
  head(sub_rows, -1),
  "\\midrule",
  tail(sub_rows, 1),
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}",
  "\\footnotesize",
  "\\item \\textit{Notes:} Prices are in francs (annual subscription within the department). Figures are derived using the \\textit{FND} database.",
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\end{table}"), tex_con)
close(tex_con)

# Même tableau pour le prix au numéro (price_issue, FND, francs). Moyenne et
# écart-type à trois décimales (prix de quelques centimes), médiane et max à deux.
iss_obs = fnd %>%
  distinct(year, newspaper_id, price_issue) %>%
  mutate(year = as.integer(year), price = as.numeric(price_issue)) %>%
  filter(year %in% all_years, !is.na(price))
iss_tab = bind_rows(iss_obs %>% group_by(year) %>% sub_stats() %>% mutate(year = as.character(year)),
                    iss_obs %>% sub_stats() %>% mutate(year = "Total"))
iss_rows = with(iss_tab, sprintf("%-12s&%12.3f&%12.2f&%12.3f&%12.2f&%12s\\\\", year, Mean, Median, SD, Max,
                                 format(N, big.mark = ",", trim = TRUE)))
tex_con = file(paste0(tab_dir, "issue_price_table.tex"), open = "w", encoding = "UTF-8")
writeLines(c(
  "\\begin{table}[!htbp]\\centering",
  "\\def\\sym#1{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
  "\\caption{Newspaper Single-Issue Prices over the Period}",
  "\\small",
  "\\begin{threeparttable}",
  "\\begin{tabular}{l*{1}{ccccc}}",
  "\\toprule",
  "            &        Mean&      Median&   Std. Dev.&         Max&           N\\\\",
  "\\label{tab:issue-prices}",
  head(iss_rows, -1),
  "\\midrule",
  tail(iss_rows, 1),
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}",
  "\\footnotesize",
  "\\item \\textit{Notes:} Prices are in francs (price of a single issue). Before 1885, fewer than 150 newspapers report a single-issue price each year. Figures are derived using the \\textit{FND} database.",
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\end{table}"), tex_con)
close(tex_con)

# Part des journaux avec une orientation politique, par année et par base
# (political_share_series.png). Orientation politique : au moins une des neuf catégories
# politiques de pol_categories (« neutral » et « non_political » ne comptent pas). Une
# observation = un journal x année (newspaper_id pour la FND, num_issn pour la PLA ; un
# journal de la PLA est politique si une de ses lignes communes l'est). Toutes les années
# de chaque base.
pol_regex = "(^|; *)(republican|centrist|socialist|conservative|monarchist|bonapartist|legitimist|orleanist|nationalist)($| *;)"
pol_share = bind_rows(
  fnd %>% distinct(newspaper_id, year, .keep_all = TRUE) %>%
    transmute(base = "FND", year, pol = grepl(pol_regex, pol_categories)),
  pla %>% group_by(num_issn, year) %>%
    summarise(pol = any(grepl(pol_regex, pol_categories)), .groups = "drop") %>%
    transmute(base = "PLA", year, pol)) %>%
  mutate(year = as.integer(year)) %>%
  group_by(base, year) %>%
  summarise(share = 100 * mean(pol), .groups = "drop") %>%
  mutate(base = factor(base, levels = c("PLA", "FND")))
p = ggplot(pol_share, aes(x = year, y = share, color = base)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  scale_color_manual(values = c("PLA" = "#C9822B", "FND" = "#4A80C4"), name = NULL) +
  scale_x_continuous(breaks = seq(1870, 1915, 5)) +
  scale_y_continuous(limits = c(0, NA), labels = function(x) paste0(x, "%")) +
  labs(x = "Year", y = "Newspapers with a political orientation") +
  theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        legend.text = element_text(size = 13))
ggsave(filename = paste0(fig_dir, "political_share_series.png"), plot = p, width = 10, height = 6, dpi = 300, bg = "white")

# Composition politique des journaux par année et par base (political_composition_share.png).
# Parts empilées à 100 % parmi les journaux avec une orientation politique (catégories de
# pol_categories ; « neutral » et « non_political » exclus, pas de « Divers »). Un journal x
# année compte pour 1 : s'il a k catégories, chacune reçoit 1/k (PLA : catégories de toutes
# ses lignes communes).
pol_levels = c(socialist = "Socialistes", republican = "Républicains", centrist = "Centristes",
               nationalist = "Nationalistes", conservative = "Conservateurs", monarchist = "Monarchistes",
               orleanist = "Orléanistes", legitimist = "Légitimistes", bonapartist = "Bonapartistes")
pol_colors = c("Socialistes" = "#9E1B1F", "Républicains" = "#F2A285", "Centristes" = "#9DC3E2",
               "Nationalistes" = "#7A6A3A", "Conservateurs" = "#5B9BD5", "Monarchistes" = "#3A6BAA",
               "Orléanistes" = "#2A4A7A", "Légitimistes" = "#2B2545", "Bonapartistes" = "#4A3A6E")
pol_long = bind_rows(
  fnd %>% distinct(newspaper_id, year, .keep_all = TRUE) %>%
    transmute(base = "FND", id = newspaper_id, year, cat = pol_categories),
  pla %>% transmute(base = "PLA", id = num_issn, year, cat = pol_categories)) %>%
  separate_rows(cat, sep = " *; *") %>%
  filter(cat %in% names(pol_levels)) %>%
  distinct(base, id, year, cat) %>%
  group_by(base, id, year) %>% mutate(w = 1 / n()) %>% ungroup()
pol_comp = pol_long %>%
  group_by(base, year = as.integer(year), cat) %>% summarise(n = sum(w), .groups = "drop") %>%
  group_by(base, year) %>% mutate(share = 100 * n / sum(n)) %>% ungroup() %>%
  mutate(cat = factor(pol_levels[cat], levels = pol_levels),
         base = factor(base, levels = c("PLA", "FND")))
p = ggplot(pol_comp, aes(x = year, y = share, fill = cat)) +
  geom_col(width = 0.9) +
  facet_wrap(~base, ncol = 1) +
  scale_fill_manual(values = pol_colors, name = NULL, drop = FALSE) +
  scale_x_continuous(breaks = seq(1870, 1915, 5)) +
  scale_y_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
  labs(x = "Year", y = "Share of political newspapers") +
  theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank(), strip.text = element_text(size = 12),
        legend.text = element_text(size = 12), panel.spacing.y = unit(1, "lines"))
ggsave(filename = paste0(fig_dir, "political_composition_share.png"), plot = p, width = 10, height = 7, dpi = 300, bg = "white")

# Figure C.3 : concentration des marchés locaux de la presse (FND). Parts de tirage
# (circulation) des journaux d'une unité (département ou arrondissement 2014) une année
# donnée, HHI = somme des parts au carré, nombre effectif = 1 / HHI, puis moyenne simple sur
# les unités ayant au moins un tirage renseigné. Toutes les années de la FND ; ronds pleins quand au moins
# 10 % des journaux de l'année ont un tirage renseigné (1879, 1880, 1884, 1885), vides sinon.
# Alsace-Moselle et région parisienne exclues (dep_missing_historical) : les grands
# quotidiens nationaux de Paris écraseraient les parts. Un panneau, nombre effectif à
# gauche, HHI à droite.
hhi_base = fnd %>%
  mutate(year = as.integer(year), circ = suppressWarnings(as.numeric(circulation))) %>%
  inner_join(communes %>% select(com_2014, arrondissement = arrondissement_code_2014,
                                 dep = department_code_2014), by = "com_2014") %>%
  filter(nchar(dep) == 2, !dep %in% dep_missing_historical)
hhi_cover = hhi_base %>% group_by(year) %>%
  summarise(share_circ = mean(!is.na(circ) & circ > 0), .groups = "drop")
hhi_obs = hhi_base %>% filter(!is.na(circ), circ > 0)
hhi_series = function(unit) {
  hhi_obs %>%
    mutate(unit = .data[[unit]]) %>%
    group_by(year, unit) %>%
    summarise(hhi = sum((circ / sum(circ))^2), .groups = "drop") %>%
    group_by(year) %>%
    summarise(eff = mean(1 / hhi), hhi = mean(hhi), n_units = n(), .groups = "drop") %>%
    left_join(hhi_cover, by = "year") %>%
    mutate(coverage = factor(ifelse(share_circ >= 0.1, "At least 10% of newspapers with circulation",
                                    "Less than 10% of newspapers with circulation"),
                             levels = c("At least 10% of newspapers with circulation",
                                        "Less than 10% of newspapers with circulation")))
}
plot_hhi = function(unit, unit_label, file) {
  d = hhi_series(unit)
  # HHI ramené à l'échelle de l'axe de gauche : y = k0 + k1 * HHI
  k1 = diff(range(d$eff)) / diff(range(d$hhi)); k0 = min(d$eff) - k1 * min(d$hhi)
  long = bind_rows(d %>% transmute(year, coverage, series = "Effective number of newspapers", y = eff),
                   d %>% transmute(year, coverage, series = "HHI", y = k0 + k1 * hhi)) %>%
    mutate(series = factor(series, levels = c("Effective number of newspapers", "HHI")))
  p = ggplot(long, aes(x = year, y = y, color = series)) +
    geom_vline(xintercept = d$year, color = "gray88", linetype = "dashed", linewidth = 0.3) +
    geom_point(aes(shape = coverage), size = 2.6, stroke = 0.9) +
    scale_color_manual(values = c("Effective number of newspapers" = "#1F3B73", "HHI" = "#A23B4C"), name = NULL) +
    scale_shape_manual(values = c(16, 1), name = NULL) +
    scale_x_continuous(breaks = d$year, expand = expansion(add = 1)) +
    scale_y_continuous(name = "Effective number of newspapers",
                       sec.axis = sec_axis(~ (. - k0) / k1, name = "HHI")) +
    labs(x = "Year",
         caption = paste0("Averages over ", unit_label, " with at least one newspaper whose circulation is reported (FND).")) +
    guides(color = guide_legend(order = 1, override.aes = list(shape = 16)),
           shape = guide_legend(order = 2, override.aes = list(color = "gray30"))) +
    theme_classic(base_size = 13) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
          legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(0, "pt"),
          legend.text = element_text(size = 10),
          plot.caption = element_text(color = "gray40", size = 9, hjust = 0))
  ggsave(filename = paste0(fig_dir, file), plot = p, width = 10, height = 6.5, dpi = 300, bg = "white")
  invisible(d)
}
plot_hhi("dep", "départements", "competition_indices.png")
plot_hhi("arrondissement", "arrondissements", "competition_indices_arrondissement.png")

# Figure C.4 : cartes de 1880 du nombre effectif de journaux et du HHI par département
# (map_dep_*). Mêmes calculs que la figure C.3. En gris : départements sans aucun tirage
# renseigné en 1880, Alsace-Moselle et région parisienne.
hhi_map_year = 1880
hhi_units = hhi_obs %>%
  filter(year == hhi_map_year) %>%
  pivot_longer(dep, names_to = "level", values_to = "unit") %>%
  group_by(level, unit) %>%
  summarise(hhi = sum((circ / sum(circ))^2), .groups = "drop") %>%
  mutate(eff = 1 / hhi)
hhi_shapes = list(
  dep = st_read("data/1_raw_data/INSEE_administrative/shapefiles/departements-20140306-100m/departements-20140306-100m.shp",
                quiet = TRUE) %>% filter(nchar(code_insee) == 2, !code_insee %in% dep_alsace_moselle) %>%
    transmute(unit = code_insee))
hhi_bins = list(
  eff = list(breaks = c(1, 2, 3, 4, 5, 6, Inf), labels = c("1–2", "2–3", "3–4", "4–5", "5–6", "6+"),
             colors = c("#EFEDF5", "#CBC9E2", "#9E9AC8", "#756BB1", "#54278F", "#3F007D"),
             title = "Effective number\nof newspapers"),
  hhi = list(breaks = c(0, 0.25, 0.5, 0.75, 1.0001), labels = c("0–0.25", "0.25–0.5", "0.5–0.75", "0.75–1"),
             colors = c("#FEE5D9", "#FCAE91", "#FB6A4A", "#CB181D"), title = "HHI"))
plot_hhi_map = function(level, var, file) {
  b = hhi_bins[[var]]
  d = hhi_shapes[[level]] %>%
    left_join(hhi_units %>% filter(level == !!level), by = "unit") %>%
    mutate(bin = cut(.data[[var]], b$breaks, labels = b$labels, right = FALSE, include.lowest = TRUE),
           bin = factor(ifelse(is.na(bin), "Missing data", as.character(bin)), levels = c(b$labels, "Missing data")))
  p = ggplot(d) +
    geom_sf(aes(fill = bin), color = "white", linewidth = 0.1, show.legend = TRUE) +
    scale_fill_manual(values = setNames(c(b$colors, "gray80"), c(b$labels, "Missing data")), drop = FALSE,
                      name = b$title) +
    guides(fill = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5,
                               label.position = "bottom", keywidth = unit(1.6, "lines"))) +
    theme_void(base_size = 12) +
    theme(legend.position = "bottom",
          legend.title = element_text(size = 10, color = "gray25"),
          legend.text = element_text(size = 9, color = "gray25"),
          legend.spacing.x = unit(2, "pt"),
          plot.margin = margin(5, 5, 5, 5))
  ggsave(filename = paste0(fig_dir, file), plot = p, width = 6, height = 6.5, dpi = 300, bg = "white")
}
plot_hhi_map("dep", "eff", paste0("map_dep_eff_newspapers", hhi_map_year, ".png"))
plot_hhi_map("dep", "hhi", paste0("map_dep_hhi", hhi_map_year, ".png"))

# Aire de diffusion déduite du titre (geo_scope1 : mots des échelons seulement ; geo_scope2 :
# règles complètes ; _st : titre + sous-titre, PLA seule). Parts par année parmi les titres
# dont l'aire est identifiée ; une observation = un journal x année, et quand un journal a
# plusieurs aires la même année (PLA, une par commune), chaque aire compte 1/k.
# Le taux d'identification (part des journaux avec une aire) est donné sous chaque graphe.
scope_levels = c("national", "region", "department", "arrondissement", "canton")
scope_labels = c("National", "Regional", "Departmental", "Arrondissement", "Canton")
scope_obs = function(d, id, vars, source) {
  d %>% select(year, id = all_of(id), all_of(vars)) %>%
    tidyr::pivot_longer(all_of(vars), names_to = "var", values_to = "scope") %>%
    distinct() %>%
    mutate(year = as.integer(year), source = source) %>%
    filter(year %in% all_years) %>%
    group_by(var, year, id) %>% mutate(w = 1 / n()) %>% ungroup()
}
scope_all = bind_rows(
  scope_obs(fnd, "newspaper_id", c("geo_scope1", "geo_scope2"), "FND"),
  scope_obs(pla, "num_issn", c("geo_scope1", "geo_scope2", "geo_scope1_st", "geo_scope2_st"), "PLA"))
scope_share = scope_all %>%
  group_by(source, var, year) %>% mutate(identified = sum(w[scope != ""]) / sum(w)) %>%
  filter(scope != "") %>%
  group_by(source, var, year, identified, scope) %>% summarise(s = sum(w), .groups = "drop") %>%
  tidyr::complete(tidyr::nesting(source, var, year, identified), scope = scope_levels, fill = list(s = 0)) %>%
  group_by(source, var, year) %>% mutate(share = s / sum(s)) %>% ungroup() %>%
  mutate(scope = factor(scope, levels = scope_levels, labels = scope_labels))
scope_pal = setNames(c("#3D2C5E", "#1B3A5C", "#2F6690", "#5FA8D3", "#A8D5BA"), scope_labels)
id_rate = function(s, v) {
  r = scope_all %>% filter(source == s, var == v) %>% summarise(r = sum(w[scope != ""]) / sum(w)) %>% pull(r)
  paste0(s, " ", round(100 * r), "%")
}
# Pas de légende sous le graphique (elle est dans la note LaTeX) : caption, avec le taux
# d'identification, est affiché dans la console.
plot_scope = function(dat, panel_var, panel_labels, caption, file) {
  message(file, " : ", caption)
  dat = dat %>% mutate(panel = factor(.data[[panel_var]], levels = names(panel_labels),
                                      labels = panel_labels),
                       scope = factor(scope, levels = rev(scope_labels)))
  p = ggplot(dat, aes(x = year, y = share, fill = scope)) +
    geom_area(color = "white", linewidth = 0.25) +
    facet_wrap(~panel, ncol = 1) +
    scale_fill_manual(values = scope_pal,
                      breaks = intersect(scope_labels, as.character(dat$scope[dat$share > 0]))) +
    scale_x_continuous(breaks = c(1871, seq(1875, 1910, 5), 1914), expand = expansion(add = 0.5)) +
    scale_y_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.25),
                       expand = expansion(mult = 0)) +
    coord_cartesian(xlim = c(1871, 1914)) +
    labs(x = NULL, y = "Share of newspapers with an identified scope", fill = NULL) +
    guides(fill = guide_legend(nrow = 1)) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "bottom",
      legend.text = element_text(size = 11),
      axis.text = element_text(color = "gray30"),
      axis.ticks.x = element_line(color = "gray60"),
      panel.grid = element_blank(),
      strip.text = element_text(face = "bold", size = 13, hjust = 0),
      panel.spacing.y = unit(1.2, "lines"),
      plot.caption = element_text(color = "gray40", size = 10, hjust = 0),
      plot.caption.position = "plot",
      plot.margin = margin(15, 15, 10, 10))
  ggsave(filename = paste0(fig_dir, file), plot = p, width = 10, height = 7.5, dpi = 300)
}
for (v in c("geo_scope1", "geo_scope2")) {
  plot_scope(scope_share %>% filter(var == v), "source",
             c(PLA = "PLA", FND = "FND"),
             paste0("Scope inferred from the title (", v, "). Newspapers with an identified scope: ",
                    id_rate("PLA", v), ", ", id_rate("FND", v), " of newspaper-years."),
             paste0(v, "_shares.png"))
}
plot_scope(scope_share %>% filter(source == "PLA", var %in% c("geo_scope1_st", "geo_scope2_st")), "var",
           c(geo_scope1_st = "PLA, scope words only",
             geo_scope2_st = "PLA, full rules"),
           paste0("Scope inferred from the title and subtitle. Newspapers with an identified scope: ",
                  sub("PLA ", "", id_rate("PLA", "geo_scope1_st")), " (scope words only), ",
                  sub("PLA ", "", id_rate("PLA", "geo_scope2_st")), " (full rules) of newspaper-years."),
           "geo_scope_st_shares.png")

# Tableau D.2 : distribution des arrondissements selon le nombre de journaux : nombre de journaux
# par arrondissement 2014 et par année, moyenne par période de 5 ans, puis classement en
# 7 catégories. Tous les arrondissements de métropole, y compris ceux sans journal ;
# départements de dep_missing exclus. Mêmes 259 arrondissements
# pour toutes les versions.
# - PLA : journaux pondérés par weight_mun (un journal présent dans plusieurs communes
#   compte une fois en tout).
# - FND : une commune par journal et par année (poids 1) ; moyennes sur les seules années
#   d'édition de chaque période (aucune avant 1879, d'où huit périodes).
# - Aire de diffusion (PLA, geo_scope1 et geo_scope1_st) : un
#   journal départemental (régional) compte aussi dans tous les arrondissements de son
#   département (de sa région 2014), un journal national dans tous les arrondissements.
#   Aire « arrondissement », « canton » ou non identifiée : arrondissement du siège
#   seulement (geo_scope1 et geo_scope1_st n'ont pas de niveau national). Un journal compte au plus une fois par
#   arrondissement (somme de ses poids weight_mun couvrant l'arrondissement, plafonnée à 1).
arr_periods = setNames(c(1871, 1876, 1881, 1886, 1891, 1896, 1901, 1906, 1911),
                       paste0(c(1871, 1876, 1881, 1886, 1891, 1896, 1901, 1906, 1911), "\u2013",
                              c(1875, 1880, 1885, 1890, 1895, 1900, 1905, 1910, 1914)))
arr_geo = rd("communes_2014.csv") %>%
  distinct(com_2014, arrondissement = arrondissement_code_2014, dep = department_code_2014,
           region = region_code_2014)
arr_universe = arr_geo %>%
  distinct(arrondissement, dep, region) %>%
  filter(nchar(dep) == 2, !dep %in% dep_missing)
n_arr = nrow(arr_universe)
arr_bins = c("0", "]0;1]", "]1;5]", "]5;10]", "]10;25]", "]25;50]", "50+")
arr_bins_tex = c("0", "$\\leq$1", "1--5", "5--10", "10--25", "25--50", "$>$50")
arr_bins_fig = c("0", "\u22641", "1\u20135", "5\u201310", "10\u201325", "25\u201350", ">50")
# Tableau en heatmap. Une ligne par période, part en % à une décimale, case colorée
# d'autant plus foncée que la part est grande (intensité = 1,2 x part, plafonnée à 60 pour
# que le texte reste lisible). Le .tex demande
# \usepackage[table]{xcolor} et définit lui-même la couleur hm.
heat_cell = function(s) {
  k = pmin(60, round(1.2 * s))
  ifelse(k >= 1, paste0("\\cellcolor{hm!", k, "}", sprintf("%.1f", s)), sprintf("%.1f", s))
}

# obs : une ligne par journal x année x commune, colonnes id, year, com_2014, w, scope
# fig : nom d'un .png facultatif, barres empilées à 100 % par période (même distribution)
arr_table = function(obs, file, caption, label, note_source, fig = NULL) {
  obs = obs %>% mutate(year = as.integer(year)) %>% filter(year %in% 1871:1914) %>%
    inner_join(arr_geo, by = "com_2014")
  covered = bind_rows(
    obs %>% filter(!scope %in% c("department", "region", "national")) %>% select(id, year, w, arrondissement),
    obs %>% filter(scope == "national") %>% select(id, year, w) %>%
      cross_join(arr_universe %>% select(arrondissement)),
    obs %>% filter(scope == "department") %>% select(id, year, w, dep) %>%
      inner_join(arr_universe %>% select(arrondissement, dep), by = "dep", relationship = "many-to-many") %>%
      select(-dep),
    obs %>% filter(scope == "region") %>% select(id, year, w, region) %>%
      inner_join(arr_universe %>% select(arrondissement, region), by = "region", relationship = "many-to-many") %>%
      select(-region)) %>%
    group_by(id, year, arrondissement) %>% summarise(w = min(1, sum(w)), .groups = "drop")
  years = sort(unique(obs$year))
  counts = covered %>%
    group_by(arrondissement, year) %>% summarise(n = sum(w), .groups = "drop") %>%
    right_join(tidyr::expand_grid(arrondissement = arr_universe$arrondissement, year = years),
               by = c("arrondissement", "year")) %>%
    mutate(n = tidyr::replace_na(n, 0),
           period = names(arr_periods)[findInterval(year, arr_periods)]) %>%
    group_by(arrondissement, period) %>% summarise(n = mean(n), .groups = "drop")
  dist = counts %>%
    mutate(bin = factor(cut(n, c(-Inf, 0, 1, 5, 10, 25, 50, Inf), labels = arr_bins), levels = arr_bins)) %>%
    count(period, bin, .drop = FALSE) %>%
    group_by(period) %>%
    mutate(share = 100 * n / sum(n), cum = rev(cumsum(rev(share)))) %>% ungroup()
  rows = dist %>% group_by(period) %>%
    summarise(row = paste0(sub("\u2013", "--", first(period)), " & ", paste(heat_cell(share), collapse = " & "), " \\\\"),
              .groups = "drop") %>%
    arrange(match(period, names(arr_periods))) %>% pull(row)
  n_periods = c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")[length(rows)]
  tex_con = file(paste0(tab_dir, file), open = "w", encoding = "UTF-8")
  writeLines(c(
    "\\begin{table}[!htbp]\\centering",
    "% requires \\usepackage[table]{xcolor} and \\usepackage{booktabs}",
    "\\definecolor{hm}{HTML}{2F6690}",
    paste0("\\caption{", caption, "}"),
    paste0("\\label{", label, "}"),
    "\\small",
    "\\setlength{\\tabcolsep}{7pt}",
    "\\renewcommand{\\arraystretch}{1.35}",
    "\\begin{threeparttable}",
    "\\begin{tabular}{l ccccccc}",
    "\\toprule",
    " & \\multicolumn{7}{c}{Number of newspapers per \\textit{arrondissement}} \\\\",
    "\\cmidrule(lr){2-8}",
    paste0("Period & ", paste(arr_bins_tex, collapse = " & "), " \\\\"),
    "\\midrule",
    rows,
    "\\bottomrule",
    "\\end{tabular}",
    "\\begin{tablenotes}",
    "\\footnotesize",
    paste0("\\item \\textit{Notes:} The table reports the share (\\%) of the ", n_arr,
           " \\textit{arrondissements} classified into seven categories according to the average number of newspapers, for each of the ",
           n_periods, " time periods. Darker cells indicate larger shares. ", note_source),
    "\\end{tablenotes}",
    "\\end{threeparttable}",
    "\\end{table}"), tex_con)
  close(tex_con)
  if (!is.null(fig)) {
    fd = dist %>%
      mutate(period = factor(period, levels = rev(names(arr_periods))),
             bin = factor(arr_bins_fig[match(bin, arr_bins)], levels = arr_bins_fig),
             lab = ifelse(share >= 4, sprintf("%.0f", share), ""))
    fig_pal = setNames(c("gray85", "#DEEBF7", "#C6DBEF", "#9ECAE1", "#4292C6", "#2171B5", "#08306B"), arr_bins_fig)
    p = ggplot(fd, aes(x = share, y = period, fill = bin)) +
      geom_col(width = 0.75, color = "white", linewidth = 0.3, position = position_stack(reverse = TRUE)) +
      geom_text(aes(label = lab, color = as.integer(bin) >= 5), size = 3.6,
                position = position_stack(vjust = 0.5, reverse = TRUE), show.legend = FALSE) +
      scale_color_manual(values = c(`FALSE` = "gray20", `TRUE` = "white")) +
      scale_fill_manual(values = fig_pal, name = "Number of newspapers per arrondissement") +
      scale_x_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.01))) +
      labs(x = paste0("Share of the ", n_arr, " arrondissements"), y = NULL) +
      guides(fill = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5,
                                 label.position = "bottom", keywidth = unit(2.4, "lines"))) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom",
            legend.title = element_text(size = 11, color = "gray25"),
            legend.text = element_text(size = 10, color = "gray25"),
            axis.text = element_text(color = "gray30"),
            panel.grid = element_blank(),
            plot.margin = margin(10, 15, 10, 10))
    ggsave(filename = paste0(fig_dir, fig), plot = p, width = 9, height = 5.5, dpi = 300, bg = "white")
  }
  invisible(dist)
}

pla_arr_obs = pla %>%
  transmute(id = num_issn, year, com_2014, w = as.numeric(weight_mun),
            geo_scope1, geo_scope2, geo_scope1_st, geo_scope2_st)
arr_note_pla = "Newspapers listed in several municipalities are split across them, so that each newspaper counts once. Figures are computed using the \\textit{PLA} database and 2014 INSEE administrative boundaries."
arr_table(pla_arr_obs %>% mutate(scope = ""),
          "arrondissement_newspapers_count.tex",
          "Distribution of Arrondissements by Number of Newspapers over the Period",
          "tab:arrondissements-distribution", arr_note_pla,
          fig = "arrondissement_newspapers_count.png")
arr_table(fnd %>% filter(!is.na(com_2014), com_2014 != "") %>%
            transmute(id = newspaper_id, year, com_2014, w = 1, scope = ""),
          "arrondissement_newspapers_count_fnd.tex",
          "Distribution of Arrondissements by Number of Newspapers over the Period (\\textit{FND})",
          "tab:arrondissements-distribution-fnd",
          "Averages are taken over the years with a directory edition (none before 1879). Figures are computed using the \\textit{FND} database and 2014 INSEE administrative boundaries.",
          fig = "arrondissement_newspapers_count_fnd.png")
# geo_scope2 et geo_scope2_st non retenus : avec eux presque tous les arrondissements
# dépassent 50 journaux, le tableau ne distingue plus rien.
arr_scope_vars = c(geo_scope1 = "title",
                   geo_scope1_st = "title and subtitle")
arr_scope_caption = c(geo_scope1 = "Circulation Area from Titles",
                      geo_scope1_st = "Circulation Area from Titles and Subtitles")
for (v in names(arr_scope_vars)) {
  arr_table(pla_arr_obs %>% mutate(scope = .data[[v]]),
            paste0("arrondissement_newspapers_count_", v, ".tex"),
            paste0("Distribution of Arrondissements by Number of Newspapers Circulating There (", arr_scope_caption[[v]], ")"),
            paste0("tab:arrondissements-distribution-", gsub("_", "-", v)),
            paste0("Each newspaper is counted in the \\textit{arrondissement} of its headquarters and, when its circulation area (inferred from its ",
                   arr_scope_vars[[v]], ") is a department or a region, in every other \\textit{arrondissement} of that department or (2014) region. Newspapers with a local circulation area, or none identified, are counted in their headquarters' \\textit{arrondissement} only. ",
                   arr_note_pla),
            fig = paste0("arrondissement_newspapers_count_", v, ".png"))
}

# Contrôles (élections, population) par commune 2014 x année #####
# control_dataset.csv (1c) : sources Cagé-Piketty, partis regroupés selon
# political_map.csv, parts en 0-1.
controls = fread("data/3_final_data/controls/control_dataset.csv",
                 colClasses = list(character = c("com_2014", "department_code_2014", "arrondissement_code_2014")),
                 encoding = "UTF-8") %>%
  as.data.frame() %>%
  filter(year %in% all_years)

# Arrondissement sf
# codes du shapefile tels quels (2A1, 2B2...) : ce sont ceux de la table des communes
arrondissement_sf <- st_read("data/1_raw_data/INSEE_administrative/shapefiles/arrondissements-20131220-100m/arrondissements-20131220-100m.shp",
                             quiet = TRUE)
arrondissement_sf = arrondissement_sf %>%
  rename(arrondissement = insee_ar) %>%
  mutate(dep = str_sub(arrondissement, 1, 2)) %>%
  filter(!(dep %in% dep_missing_historical),
         str_count(arrondissement) <= 3)

# DATA CLEANING #####

arrondissement_data = controls %>%
  group_by(com_2014) %>%
  arrange(year) %>%
  mutate(pop = na.approx(pop, year, na.rm = FALSE, maxgap  = 5)) %>%
  ungroup() %>%
  rename(arrondissement = arrondissement_code_2014, dep = department_code_2014) %>%
  filter(!is.na(arrondissement), arrondissement != "") %>%
  group_by(arrondissement, year, dep) %>%
  summarise(pol_monarchiste = 100*sum(pol_monarchiste*votants, na.rm = TRUE) / sum(votants, na.rm = TRUE),
            pol_republicain = 100*sum(pol_republicain*votants, na.rm = TRUE) / sum(votants, na.rm = TRUE),
            pol_socialiste = 100*sum(pol_socialiste*votants, na.rm = TRUE) / sum(votants, na.rm = TRUE),
            pol_conservateur = 100*sum(pol_conservateur*votants, na.rm = TRUE) / sum(votants, na.rm = TRUE),
            pol_legitimiste = 100*sum(pol_legitimiste*votants, na.rm = TRUE) / sum(votants, na.rm = TRUE),
            pol_orleaniste = 100*sum(pol_orleaniste*votants, na.rm = TRUE) / sum(votants, na.rm = TRUE),
            pol_bonapartiste = 100*sum(pol_bonapartiste*votants, na.rm = TRUE) / sum(votants, na.rm = TRUE),
            pol_participation = 100*sum(votants, na.rm = TRUE) / sum(inscrits, na.rm = TRUE),
            total_votants = sum(votants, na.rm = TRUE),
            pop = sum(pop, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(total_votants = ifelse(total_votants == 0, NA, total_votants)) %>%
  left_join(arrondissement_sf %>%
              select(arrondissement, nb_comm, surf_km2) %>%
              st_drop_geometry(),
            by = "arrondissement")

# PANEL DES JOURNAUX : une ligne par journal x commune x année, avec un poids.
#  - FND : une commune par ligne, poids 1 ; orientation et spécialité de l'annuaire.
#  - PLA non reliée à l'annuaire (si include_pla_only) : poids weight_mun_crosswalk (0
#    pour les communes de statut 2, sans doute quittées) ; orientation de la PLA.
pol_groups = c("republican", "centrist", "socialist", "conservative", "monarchist",
               "bonapartist", "legitimist", "orleanist", "nationalist")
spe_groups = c("worker", "religious", "agriculture", "economic", "culture")
pol_cols = paste0(pol_groups, "_pol")
spe_cols = paste0(spe_groups, "_spe")
has_cat = function(x, cat) as.numeric(grepl(paste0("(^|; *)", cat, "($| *;)"), x))

fnd_panel = fnd %>%
  transmute(id = paste0("FND_", newspaper_id), year = as.integer(year), com_2014,
            weight = 1, pol_categories, spe_categories)
pla_only = pla %>%
  anti_join(crosswalk, by = "PLA_newspaper_mun_year_id") %>%
  left_join(pla_weights, by = "PLA_newspaper_mun_year_id") %>%
  transmute(id = paste0("PLA_", num_issn), year = as.integer(year), com_2014,
            weight = as.numeric(weight_mun_crosswalk), pol_categories, spe_categories = "") %>%
  filter(weight > 0)
newspaper_panel = bind_rows(fnd_panel, if (include_pla_only) pla_only) %>%
  filter(year %in% all_years)
for (g in pol_groups) newspaper_panel[[paste0(g, "_pol")]] = has_cat(newspaper_panel$pol_categories, g)
for (g in spe_groups) newspaper_panel[[paste0(g, "_spe")]] = has_cat(newspaper_panel$spe_categories, g)
newspaper_panel = newspaper_panel %>%
  mutate(political = as.numeric(rowSums(across(all_of(pol_cols))) > 0),
         specialite = as.numeric(rowSums(across(all_of(spe_cols))) > 0),
         nonna = as.numeric(political + specialite > 0))
message("[A3] panel : ", nrow(newspaper_panel), " lignes (FND ", sum(startsWith(newspaper_panel$id, "FND_")),
        " ; PLA seule ", sum(startsWith(newspaper_panel$id, "PLA_")), ")")

analysis_data = newspaper_panel %>%
  left_join(communes, by = "com_2014") %>%
  filter(!is.na(arrondissement_code_2014)) %>%
  mutate(arrondissement = arrondissement_code_2014,
         dep = department_code_2014) %>%
  group_by(arrondissement, year, dep) %>%
  summarise(across(all_of(pol_cols), ~ sum(.x*weight, na.rm = TRUE),
                   .names = "news_{.col}"),
            across(all_of(spe_cols), ~ sum(.x*weight, na.rm = TRUE),
                   .names = "news_{.col}"),
            news_poli = sum(political*weight, na.rm = TRUE),
            news_nonna = sum(nonna*weight, na.rm = TRUE),
            news_count = sum(1*weight, na.rm = TRUE),
            .groups = "drop") %>%
  full_join(arrondissement_data,
            by = c("arrondissement", "year", "dep"),
            relationship = "one-to-one") %>%
  full_join(expand.grid(year = all_years,
                        arrondissement = arrondissement_sf$arrondissement,
                        stringsAsFactors = FALSE),
            by = c("year", "arrondissement")) %>%
  mutate(dep = ifelse(is.na(dep), str_sub(arrondissement, 1, 2), dep),
         across(starts_with("news_"), ~replace_na(.x, 0)))

# Figure 5 : densité de la presse par arrondissement (journaux de la PLA pour 10 000
# habitants) en 1871, 1885, 1900 et 1914, une carte par année. Journaux pondérés par
# weight_mun (un journal présent dans plusieurs communes compte une fois en tout),
# population de l'arrondissement d'après les contrôles. Gris : départements de dep_missing.
density_years = c(1871, 1885, 1900, 1914)
density_bins = c("0–0.5", "0.5–1", "1–1.5", "1.5–2", "2–2.5", "2.5+", "Missing data")
density_pal = setNames(c("#FEE5D9", "#FCBBA1", "#FC9272", "#FB6A4A", "#DE2D26", "#A50F15", "gray80"),
                       density_bins)
density_data = pla %>%
  mutate(year = as.integer(year), weight = as.numeric(weight_mun)) %>%
  filter(year %in% density_years) %>%
  inner_join(communes %>% select(com_2014, arrondissement = arrondissement_code_2014), by = "com_2014") %>%
  group_by(arrondissement, year) %>% summarise(news = sum(weight), .groups = "drop")
# shapefile complet (arrondissement_sf exclut l'Alsace-Moselle et la région parisienne),
# pour que ces arrondissements apparaissent en gris
density_sf = st_read("data/1_raw_data/INSEE_administrative/shapefiles/arrondissements-20131220-100m/arrondissements-20131220-100m.shp",
                     quiet = TRUE) %>%
  rename(arrondissement = insee_ar) %>%
  filter(str_count(arrondissement) <= 3, !str_sub(arrondissement, 1, 2) %in% dep_alsace_moselle)
for (y in density_years) {
  map_y = density_sf %>%
    select(arrondissement, geometry) %>%
    left_join(arrondissement_data %>% filter(year == y) %>% select(arrondissement, pop),
              by = "arrondissement") %>%
    left_join(density_data %>% filter(year == y) %>% select(arrondissement, news),
              by = "arrondissement") %>%
    mutate(news = replace_na(news, 0),
           density = 10000 * news / pop,
           dep = str_sub(arrondissement, 1, 2),
           bin = case_when(dep %in% dep_missing | is.na(pop) | pop == 0 ~ "Missing data",
                           density < 0.5 ~ "0–0.5", density < 1 ~ "0.5–1",
                           density < 1.5 ~ "1–1.5", density < 2 ~ "1.5–2",
                           density < 2.5 ~ "2–2.5", TRUE ~ "2.5+"),
           bin = factor(bin, levels = density_bins))
  p = ggplot(map_y) +
    geom_sf(aes(fill = bin), color = "white", linewidth = 0.1, show.legend = TRUE) +
    scale_fill_manual(values = density_pal, drop = FALSE,
                      name = "Newspapers per\n10,000 inhabitants") +
    guides(fill = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5,
                               label.position = "bottom", keywidth = unit(1.6, "lines"))) +
    theme_void(base_size = 12) +
    theme(legend.position = "bottom",
          legend.title = element_text(size = 10, color = "gray25"),
          legend.text = element_text(size = 9, color = "gray25"),
          legend.spacing.x = unit(2, "pt"),
          plot.margin = margin(5, 5, 5, 5))
  ggsave(filename = paste0(fig_dir, "map_arr_ratio_news_pop_10000", y, ".png"),
         plot = p, width = 6, height = 6.5, dpi = 300, bg = "white")
}

# Tableau des corrélations de densité (journaux de la PLA pour 10 000 habitants, pondérés
# par weight_mun) entre 1871, 1885, 1900 et 1914, sur les arrondissements hors dep_missing.
density_wide = arrondissement_data %>%
  filter(year %in% density_years, !dep %in% dep_missing, pop > 0) %>%
  select(arrondissement, year, pop) %>%
  left_join(density_data, by = c("arrondissement", "year")) %>%
  mutate(news = replace_na(news, 0), density = 10000 * news / pop) %>%
  select(arrondissement, year, density) %>%
  pivot_wider(names_from = year, values_from = density)
corr_cell = function(a, b) {
  ct = cor.test(density_wide[[a]], density_wide[[b]])
  stars = ifelse(ct$p.value < 0.01, "\\sym{***}", ifelse(ct$p.value < 0.05, "\\sym{**}",
                 ifelse(ct$p.value < 0.1, "\\sym{*}", "")))
  paste0(sprintf("%.3f", ct$estimate), stars)
}
corr_years = as.character(density_years)
corr_rows = sapply(seq_along(corr_years), function(i) {
  cells = sapply(seq_along(corr_years), function(j)
    if (j < i) corr_cell(corr_years[i], corr_years[j]) else if (j == i) "1" else "")
  paste0(corr_years[i], " & ", paste(cells, collapse = " & "), " \\\\")
})
tex_con = file(paste0(tab_dir, "arrondissement_newspapers_correlation.tex"), open = "w", encoding = "UTF-8")
writeLines(c(
  "\\begin{table}[!htbp]\\centering",
  "\\def\\sym#1{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
  "\\caption{Correlation Coefficients between Newspaper Density (per 10,000 inhabitants) over the Period}",
  "\\small",
  "\\begin{threeparttable}",
  "\\begin{tabular}{l*{4}{c}}",
  "\\hline\\hline",
  paste0(" & ", paste(corr_years, collapse = " & "), " \\\\"),
  "\\hline",
  corr_rows,
  "\\hline\\hline",
  "\\end{tabular}",
  "\\begin{tablenotes}",
  "\\footnotesize",
  paste0("\\item \\textit{Notes:} This table shows the correlation coefficients between the measures of newspaper density (per 10,000 inhabitants) over the period, across the ",
         nrow(density_wide), " \\textit{arrondissements}. Newspapers listed in several municipalities are split across them, so that each newspaper counts once. Figures are computed using the \\textit{PLA} database and 2014 INSEE administrative boundaries. \\sym{*} \\(p<0.10\\), \\sym{**} \\(p<0.05\\), \\sym{***} \\(p<0.01\\)."),
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\label{tab:corr-arr}",
  "\\end{table}"), tex_con)
close(tex_con)

# Tableaux 3, D.7 et D.8 : nombre (densité) de journaux de la PLA et caractéristiques
# socio-démographiques. Tableau 3 : PPML sur le nombre de
# journaux par arrondissement x année (1871-1914) ; D.7 : OLS sur les journaux pour 10 000
# habitants, même niveau ; D.8 : PPML par département, avec en plus le sexe et l'âge.
# Journaux pondérés par weight_mun, unités sans journal incluses (0), départements de
# dep_missing exclus.
# Contrôles Cagé-Piketty par commune, agrégés à l'arrondissement 2014 :
# sommes pour la population, les alphabétisés/non-alphabétisés, les étrangers/Français et la
# population par taille d'agglomération (vbbm) ; moyennes pondérées par la population pour
# le revenu par habitant (revratio).
cp_dir = "data/1_raw_data/data_cage/"
cp_long = function(d, stems, fun = function(x) sum(x, na.rm = TRUE)) {
  d %>% as.data.frame() %>%
    select(codecommune, matches(paste0("^(", paste(stems, collapse = "|"), ")(18[7-9][0-9]|19(0[0-9]|1[0-4]))$"))) %>%
    pivot_longer(-codecommune, names_to = c(".value", "year"), names_pattern = "^(.*?)(\\d{4})$") %>%
    mutate(year = as.integer(year), com_2014 = ifelse(grepl("^751[0-2][0-9]$", codecommune), "75056", codecommune)) %>%
    # quelques codes en double dans les fichiers (Paris, communes fusionnées) : une ligne par
    # commune 2014 x année avant les jointures
    group_by(com_2014, year) %>%
    summarise(across(all_of(stems), ~ if (all(is.na(.x))) NA_real_ else fun(.x)), .groups = "drop")
}
cp_read = function(f) fread(paste0(cp_dir, f), encoding = "UTF-8", colClasses = list(character = "codecommune"))
cp_mean = function(x) mean(x, na.rm = TRUE)
cp_com = cp_long(cp_read("Alphabetisation_csv/alphabetisationcommunes.csv"), c("alpha", "nonal")) %>%
  full_join(cp_long(cp_read("Nationalites_csv/Nationalites_csv/etrangerscommunes.csv"), c("etranger", "francais")),
            by = c("com_2014", "year")) %>%
  full_join(cp_long(cp_read("Taille_agglo_commune_csv/Taille_agglo_commune_csv/popcommunesvbbm.csv"), "vbbm",
                    function(x) max(x, na.rm = TRUE)), by = c("com_2014", "year")) %>%
  full_join(cp_long(cp_read("Revenus_csv/Revenus_csv/revcommunes.csv"), "revratio", cp_mean),
            by = c("com_2014", "year"))
# âge et sexe (tableau D.8) : parts par département seulement (le fichier communal de
# Cagé-Piketty commence en 1960).
dep_age = haven::read_dta(paste0(cp_dir, "Age_csp/agesexdepartements.dta")) %>%
  mutate(dep = as.character(dep)) %>%
  select(dep, matches("^(propf|prop014|prop1539|prop4059)\\d{4}$")) %>%
  pivot_longer(-dep, names_to = c(".value", "year"), names_pattern = "^(.*?)(\\d{4})$") %>%
  mutate(year = as.integer(year)) %>%
  rename(unit = dep)
# Distance à Paris, en log des km entre le centroïde géométrique de l'unité
# (shapefile INSEE 2014, Lambert 93) et Notre-Dame de Paris. Fixe dans le temps : absorbée
# par les effets fixes unité dans la colonne panel.
unit_dist_paris = function(unit) {
  shp = if (unit == "dep") {
    st_read("data/1_raw_data/INSEE_administrative/shapefiles/departements-20140306-100m/departements-20140306-100m.shp",
            quiet = TRUE) %>% filter(nchar(code_insee) == 2) %>% transmute(unit = code_insee)
  } else {
    st_read("data/1_raw_data/INSEE_administrative/shapefiles/arrondissements-20131220-100m/arrondissements-20131220-100m.shp",
            quiet = TRUE) %>% filter(str_count(insee_ar) <= 3) %>% transmute(unit = insee_ar)
  }
  shp = st_transform(st_make_valid(shp), 2154)
  paris = st_transform(st_sfc(st_point(c(2.3499, 48.8530)), crs = 4326), 2154)
  tibble(unit = shp$unit,
         l_dist_paris = log(as.numeric(st_distance(st_centroid(st_geometry(shp)), paris)[, 1]) / 1000))
}
# Données par unité (arrondissement ou département) x année : journaux de la PLA pondérés
# par weight_mun (0 si aucun), contrôles agrégés comme ci-dessus, z-scores sur
# l'échantillon d'estimation.
reg_unit_data = function(unit) {
  controls %>%
    filter(year %in% 1871:1914, !is.na(pop), pop > 0) %>%
    select(com_2014, year, pop, arrondissement = arrondissement_code_2014, dep = department_code_2014) %>%
    filter(nchar(dep) == 2, !dep %in% dep_missing) %>%
    mutate(unit = .data[[unit]]) %>%
    left_join(cp_com, by = c("com_2014", "year")) %>%
    group_by(unit, year) %>%
    summarise(across(c(alpha, nonal, etranger, francais), ~ sum(.x, na.rm = TRUE)),
              vbbm1 = sum(pop[vbbm %in% 1]), vbbm2 = sum(pop[vbbm %in% 2]), vbbm3 = sum(pop[vbbm %in% 3]),
              revratio = weighted.mean(revratio[!is.na(revratio)], pop[!is.na(revratio)]),
              pop = sum(pop), .groups = "drop") %>%
    left_join(pla %>%
                mutate(year = as.integer(year), w = as.numeric(weight_mun)) %>%
                inner_join(communes %>% select(com_2014, arrondissement = arrondissement_code_2014,
                                               dep = department_code_2014), by = "com_2014") %>%
                mutate(unit = .data[[unit]]) %>%
                group_by(unit, year) %>% summarise(total_newspapers = sum(w), .groups = "drop"),
              by = c("unit", "year")) %>%
    { if (unit == "dep") left_join(., dep_age, by = c("unit", "year"))
      else mutate(., propf = NA_real_, prop014 = NA_real_, prop1539 = NA_real_, prop4059 = NA_real_) } %>%
    left_join(unit_dist_paris(unit), by = "unit") %>%
    mutate(total_newspapers = replace_na(total_newspapers, 0),
           density = 10000 * total_newspapers / pop,
           l_pop = log(pop),
           sh_alpha = alpha / (alpha + nonal), sh_etranger = etranger / (etranger + francais),
           sh_vbbm1 = vbbm1 / pop, sh_vbbm2 = vbbm2 / pop, sh_vbbm3 = vbbm3 / pop,
           across(c(propf, prop014, prop1539, prop4059, sh_alpha, sh_etranger, sh_vbbm1, sh_vbbm2, sh_vbbm3,
                    revratio),
                  ~ (.x - mean(.x, na.rm = TRUE)) / sd(.x, na.rm = TRUE), .names = "std_{.col}"))
}
reg_labels = c(l_pop = "Population (log)", std_propf = "Share of Women", std_prop014 = "Share aged 0-14",
               std_prop1539 = "Share aged 15-39", std_prop4059 = "Share aged 40-59",
               std_sh_alpha = "Share of Literate", std_sh_etranger = "Share of Foreigners",
               std_sh_vbbm1 = "Share living in a Village", std_sh_vbbm2 = "Share living in a Town",
               std_sh_vbbm3 = "Share living in a Suburb", std_revratio = "Income per Capita",
               l_dist_paris = "Distance to Paris (log)")
reg_stars = function(p) ifelse(p < 0.01, "\\sym{***}", ifelse(p < 0.05, "\\sym{**}", ifelse(p < 0.1, "\\sym{*}", "")))
# Modèles : un par ensemble de variables en coupe (sans effets fixes), plus le dernier
# ensemble avec effets fixes unité et année. Pas de constante ni de modèle à effets fixes
# seuls ; ligne « within » pour la part de la variation intra-unité expliquée.
reg_models = function(d, y, xs, est) {
  fit = function(f) if (est == "ppml") fepois(f, data = d, cluster = ~unit) else feols(f, data = d, cluster = ~unit)
  c(lapply(xs, function(x) fit(as.formula(paste(y, "~", paste(x, collapse = " + "))))),
    # panel : dernier ensemble sans la distance à Paris (fixe dans le temps, absorbée par l'effet fixe unité)
    list(fit(as.formula(paste(y, "~", paste(setdiff(xs[[length(xs)]], "l_dist_paris"), collapse = " + "),
                              "| unit + year")))))
}
reg_table = function(models, d, y, file, caption, label, depvar, unit_name, est, note) {
  k = length(models)
  vars = intersect(names(reg_labels), unique(unlist(lapply(models, function(m) names(coef(m))))))
  body = unlist(lapply(vars, function(v) {
    b = sapply(models, function(m) if (v %in% names(coef(m)))
      paste0(sprintf("%.3f", coef(m)[[v]]), reg_stars(pvalue(m)[[v]])) else "")
    s = sapply(models, function(m) if (v %in% names(coef(m))) sprintf("(%.3f)", se(m)[[v]]) else "")
    c(paste0(reg_labels[[v]], " & ", paste(b, collapse = " & "), " \\\\"),
      paste0(" & ", paste(s, collapse = " & "), " \\\\"), "[0.5em]")
  }))
  row = function(lab, x) paste0(lab, " & ", paste(x, collapse = " & "), " \\\\")
  fe = c(rep("", k - 1), "\\ding{51}")
  r2 = if (est == "ppml") c("Pseudo R2", "pr2", "Within pseudo R2", "wpr2") else c("R2", "r2", "Within R2", "wr2")
  tex_con = file(paste0(tab_dir, file), open = "w", encoding = "UTF-8")
  writeLines(c(
    "\\begin{table}[!htbp]\\centering",
    "\\def\\sym#1{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
    paste0("\\caption{", caption, "}"),
    "\\small",
    "\\begin{threeparttable}",
    paste0("\\begin{tabular}{l*{", k, "}{c}}"),
    "\\hline\\hline",
    paste0(" & \\multicolumn{", k, "}{c}{", depvar, "} \\\\"),
    paste0(" & \\multicolumn{", k - 1, "}{c}{Pooled Cross-Section} & Panel \\\\"),
    paste0("\\cline{2-", k, "} \\cline{", k + 1, "-", k + 1, "}"),
    row("", paste0("(", 1:k, ")")),
    "\\hline",
    head(body, -1),
    "\\hline",
    row("Mean outcome", sprintf("%.3f", sapply(models, function(m) mean(d[[y]][obs(m)])))),
    "\\hline",
    row("Year FE", fe),
    row(paste(unit_name, "FE"), fe),
    "\\hline",
    row("Observations", format(sapply(models, nobs), big.mark = ",")),
    row(r2[1], sprintf("%.3f", sapply(models, function(m) fitstat(m, r2[2])[[1]]))),
    row(r2[3], c(rep("", k - 1), sprintf("%.3f", fitstat(models[[k]], r2[4])[[1]]))),
    "\\hline\\hline",
    "\\end{tabular}",
    "\\begin{tablenotes}",
    "\\tiny",
    paste0("\\item \\textit{Notes:} ", note),
    "\\end{tablenotes}",
    "\\end{threeparttable}",
    paste0("\\label{", label, "}"),
    "\\end{table}"), tex_con)
  close(tex_con)
}
reg_note_bins = "The reference category for the territory bins is the share of individuals living in a metropole (\\textit{Village} = communes belonging to agglomerations with fewer than 2,000 inhabitants, \\textit{Town} = communes belonging to agglomerations between 2,000 and 100,000 inhabitants, \\textit{Suburb} = secondary communes of agglomerations with more than 100,000 inhabitants, \\textit{Metropole} = main communes of agglomerations with more than 100,000 inhabitants.)"
reg_note_econ = function(u) paste0("The \\textit{Income per Capita} variable is defined as the average per capita income of the ", u, ", expressed as a ratio of the average per capita income of metropolitan France. \\textit{Distance to Paris} is the log of the distance (km) between the centroid of the ", u, " and Paris; being time-invariant, it is absorbed by the ", u, " fixed effects in the panel specification. Standard errors are reported in parentheses and are clustered at the ", u, " level. \\sym{*} \\(p<0.10\\), \\sym{**} \\(p<0.05\\), \\sym{***} \\(p<0.01\\).")
reg_note_dep = function(d, u, us, what = "number of newspapers") paste0("The dependent variable is the ", what,
  " of the \\textit{PLA} database in the ", u, " and year (", min(d$year), "--", max(d$year), ", ", n_distinct(d$unit), " ", us,
  "); newspapers listed in several municipalities are split across them, so that each newspaper counts once.")
# Distance à Paris (log) dans la dernière colonne en coupe seulement, avec toutes les
# autres variables.
x_base = list(c("std_sh_alpha", "std_sh_etranger"),
              c("std_sh_alpha", "std_sh_etranger", "std_sh_vbbm1", "std_sh_vbbm2", "std_sh_vbbm3"),
              c("std_sh_alpha", "std_sh_etranger", "std_sh_vbbm1", "std_sh_vbbm2", "std_sh_vbbm3",
                "std_revratio"),
              c("std_sh_alpha", "std_sh_etranger", "std_sh_vbbm1", "std_sh_vbbm2", "std_sh_vbbm3",
                "std_revratio", "l_dist_paris"))

# Tableau 3 : PPML, nombre de journaux, arrondissement
t3_data = reg_unit_data("arrondissement")
t3_models = reg_models(t3_data, "total_newspapers", c(list("l_pop"), lapply(x_base, function(x) c("l_pop", x))), "ppml")
reg_table(t3_models, t3_data, "total_newspapers", "arrondissement_newspapers_characteristics.tex",
          "Number of Newspapers and Socio-demographic Characteristics, at the Arrondissement-Level",
          "tab:arrondissement-characteristics", "Newspapers (count)", "Arrondissement", "ppml",
          paste("Pseudo Maximum Likelihood Estimator (PPML) regressions.", reg_note_dep(t3_data, "\\textit{arrondissement}", "\\textit{arrondissements}"),
                "All variables are expressed as z-scores, except population and distance to Paris, which are log-transformed.",
                reg_note_bins, reg_note_econ("arrondissement")))

# Tableau D.7 : OLS, journaux pour 10 000 habitants, arrondissement (sans la population)
d7_models = reg_models(t3_data, "density", x_base, "ols")
reg_table(d7_models, t3_data, "density", "arrondissement_density_characteristics.tex",
          "Newspaper Density and Socio-demographic Characteristics, at the Arrondissement-Level",
          "tab:arrondissement-density-characteristics", "Newspaper density (per 10,000 inhabitants)", "Arrondissement", "ols",
          paste("OLS regressions.", reg_note_dep(t3_data, "\\textit{arrondissement}", "\\textit{arrondissements}",
                                                 "number of newspapers per 10,000 inhabitants"),
                "All variables are expressed as z-scores, except distance to Paris, which is log-transformed.", reg_note_bins, reg_note_econ("arrondissement")))

# Tableau D.8 : PPML, nombre de journaux, département, avec l'âge et le sexe
d8_data = reg_unit_data("dep")
x_age = c("std_propf", "std_prop014", "std_prop1539", "std_prop4059")
d8_models = reg_models(d8_data, "total_newspapers",
                       c(list("l_pop", c("l_pop", x_age)), lapply(x_base, function(x) c("l_pop", x_age, x))), "ppml")
reg_table(d8_models, d8_data, "total_newspapers", "department_newspapers_characteristics.tex",
          "Number of Newspapers and Socio-demographic Characteristics, at the Department-Level",
          "tab:department-characteristics", "Newspapers (count)", "Department", "ppml",
          paste("Pseudo Maximum Likelihood Estimator (PPML) regressions.", reg_note_dep(d8_data, "department", "departments"),
                "All variables are expressed as z-scores, except population and distance to Paris, which are log-transformed. The reference category for the age bins is the share of individuals aged 60 and over.",
                reg_note_bins, reg_note_econ("department")))

# Descriptive Statistics #####

pol_vars = paste0("news_", pol_cols)
pol_vars_labels = pol_vars %>%
  gsub("news_", "", .) %>%
  gsub("_pol", "", .) %>%
  tools::toTitleCase(.)
names(pol_vars_labels) <- pol_vars
pol_vars_labels[["news_total"]] <- "All newspapers"
pol_vars_labels[["news_poli"]] <- "Political newspapers"
spe_vars = paste0("news_", spe_cols)
spe_vars_labels = spe_vars %>%
  gsub("news_", "", .) %>%
  gsub("_spe", "", .) %>%
  tools::toTitleCase(.)
names(spe_vars_labels) <- spe_vars
spe_vars_labels[["news_total"]] <- "All"
spe_vars_labels[["news_nonna"]] <- "All"
spe_vars_labels[["news_poli"]] <- "Political"
color_scheme <- c(
  "news_poli"             = "#C0C0C0",
  "news_count"            = "#000000",
  "news_nonna"            = "#000000",
  "news_republican_pol"   = "#B2DF8A",
  "news_centrist_pol"     = "#FFFF66",
  "news_socialist_pol"    = "#FF6B81",
  "news_conservative_pol" = "#A6CEE3",
  "news_monarchist_pol"   = "#6CA0DC",
  "news_bonapartist_pol"  = "#D8BFD8",
  "news_legitimist_pol"   = "#CBA0E3",
  "news_orleanist_pol"    = "#A569BD",
  "news_nationalist_pol"  = "#FFDAB9",
  "news_worker_spe"       = "#FF6B81",
  "news_religious_spe"    = "#A6CEE3",
  "news_economic_spe"     = "#6CA0DC",
  "news_agriculture_spe"  = "#B2DF8A",
  "news_culture_spe"      = "#A569BD"
)
line_theme = theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "plain"),
    legend.text = element_text(size = 12),
    plot.title = element_text(face = "plain", size = 16),
    plot.subtitle = element_text(size = 13, color = "gray40"),
    axis.title = element_text(face = "plain"),
    axis.text = element_text(color = "gray30"),
    panel.grid.major = element_line(color = "gray90"),
    panel.grid.minor = element_blank()
  )

# Evolution of the Number of newspaper in arrondissement by Specialisation
plot_data <- analysis_data %>%
  filter(year %in% annuaire_years,
         !(dep %in% dep_missing_historical)) %>%
  group_by(year) %>%
  summarise(across(all_of(spe_vars), ~ mean(.x, na.rm = TRUE)),
            news_count = mean(news_count, na.rm = TRUE),
            news_poli = mean(news_poli, na.rm = TRUE)) %>%
  pivot_longer(cols = starts_with("news"),
               names_to = "news_type",
               values_to = "mean_count") %>%
  mutate(news_type = factor(news_type, levels = c("news_count", "news_poli", spe_vars))) %>%
  droplevels()
custom_scale = scale_color_manual(
  values = color_scheme[names(color_scheme) %in% levels(plot_data$news_type)],
  labels = spe_vars_labels[names(spe_vars_labels) %in% levels(plot_data$news_type)])
p = ggplot(plot_data,
           aes(x = year, y = mean_count, color = news_type)) +
  geom_line(linewidth = 1.5, alpha = 0.8) +
  geom_point(size = 3, alpha = 0.9) +
  custom_scale +
  labs(x = "Year", y = "Mean Count", color = "Specialisation") +
  line_theme +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))
ggsave(filename = paste0(fig_dir, "newspaper_count_nonpol_group_arrondissement.png"),
       plot = p, width = 10, height = 7)

# Evolution of the Share of newspaper in arrondissement by Specialisation
plot_data <- analysis_data %>%
  filter(year %in% annuaire_years,
         !(dep %in% dep_missing_historical)) %>%
  group_by(year) %>%
  summarise(across(all_of(spe_vars), ~ 100*mean(.x/news_count, na.rm = TRUE)),
            news_poli = 100*mean(news_poli/news_count, na.rm = TRUE)) %>%
  pivot_longer(cols = starts_with("news"),
               names_to = "news_type",
               values_to = "mean_count") %>%
  mutate(news_type = factor(news_type, levels = c("news_poli", spe_vars))) %>%
  droplevels()
custom_scale = scale_color_manual(
  values = color_scheme[names(color_scheme) %in% levels(plot_data$news_type)],
  labels = spe_vars_labels[names(spe_vars_labels) %in% levels(plot_data$news_type)])
p = ggplot(plot_data,
           aes(x = year, y = mean_count, color = news_type)) +
  geom_line(linewidth = 1.5, alpha = 0.8) +
  geom_point(size = 3, alpha = 0.9) +
  custom_scale +
  labs(x = "Year", y = "Share (%)", color = "Specialisation") +
  line_theme +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))
ggsave(filename = paste0(fig_dir, "newspaper_share_nonpol_group_arrondissement.png"),
       plot = p, width = 10, height = 7)

# Evolution of the Number of newspaper in arrondissement by political group
plot_data <- analysis_data %>%
  filter(year %in% annuaire_years,
         !(dep %in% dep_missing_historical)) %>%
  group_by(year) %>%
  summarise(across(all_of(pol_vars), ~ mean(.x, na.rm = TRUE))) %>%
  pivot_longer(cols = starts_with("news"),
               names_to = "news_type",
               values_to = "mean_count") %>%
  mutate(news_type = factor(news_type, levels = pol_vars)) %>%
  droplevels()
custom_scale = scale_color_manual(
  values = color_scheme[names(color_scheme) %in% levels(plot_data$news_type)],
  labels = pol_vars_labels[names(pol_vars_labels) %in% levels(plot_data$news_type)])
p = ggplot(plot_data,
           aes(x = year, y = mean_count, color = news_type)) +
  geom_line(linewidth = 1.5, alpha = 0.8) +
  geom_point(size = 3, alpha = 0.9) +
  custom_scale +
  labs(x = "Year", y = "Mean Count", color = "Political Affiliation ") +
  line_theme +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))
ggsave(filename = paste0(fig_dir, "newspaper_count_political_group_arrondissement.png"),
       plot = p, width = 10, height = 7)

# Evolution of the Share of political newspaper in arrondissement by political group
plot_data <- analysis_data %>%
  filter(year %in% annuaire_years,
         !(dep %in% dep_missing_historical)) %>%
  group_by(year) %>%
  summarise(across(all_of(pol_vars), ~ 100*mean(.x/news_poli, na.rm = TRUE))) %>%
  pivot_longer(cols = starts_with("news"),
               names_to = "news_type",
               values_to = "mean_count") %>%
  mutate(news_type = factor(news_type, levels = pol_vars)) %>%
  droplevels()
custom_scale = scale_color_manual(
  values = color_scheme[names(color_scheme) %in% levels(plot_data$news_type)],
  labels = pol_vars_labels[names(pol_vars_labels) %in% levels(plot_data$news_type)])
p = ggplot(plot_data,
           aes(x = year, y = mean_count, color = news_type)) +
  geom_line(linewidth = 1.5, alpha = 0.8) +
  geom_point(size = 3, alpha = 0.9) +
  custom_scale +
  labs(x = "Year", y = "Mean Share (%)", color = "Political Affiliation") +
  line_theme +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))
ggsave(filename = paste0(fig_dir, "newspaper_share_political_group_arrondissement.png"),
       plot = p, width = 10, height = 7)

# Maps

plot_sf_filled <- function(df, fill_palette, title = NULL, subtitle = NULL, legend = NULL, save_path  = NULL) {
  p = ggplot(df) +
    geom_sf(aes(fill = variable), color = "gray90", size = 0.2) +
    geom_sf(data = sf::st_union(df), fill = NA, color = "black", size = 0.2) +
    scale_fill_brewer(
      palette = fill_palette,
      na.value = "lightgray",
      name = legend
    ) +
    facet_wrap(~ year) +
    theme_minimal(base_size = 14) +
    labs(
      title = title,
      subtitle = subtitle
    ) +
    theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 12, color = "gray40", hjust = 0.5),
      legend.title = element_text(face = "bold"),
      legend.text = element_text(size = 10),
      axis.text = element_blank(),
      axis.title = element_blank(),
      panel.grid = element_blank(),
      strip.background = element_rect(fill = "gray90", color = NA),
      strip.text = element_text(face = "bold", color = "gray30"),
      legend.position = "right"
    )

  if (!is.null(save_path)) {
    ggsave(filename = save_path, plot = p, width = 10, height = 7)
  }
  return(p)
}

plot_data_creator <- function(df, years, excluded_deps) {
  year = unique(df$year)
  plot_data <- arrondissement_sf %>%
    select(-dep) %>%
    crossing(year) %>%
    st_set_geometry("geometry") %>%
    select(arrondissement, year, geometry) %>%
    left_join(df %>%
                select(year, dep, arrondissement, variable, round_value) %>%
                mutate(original_variable = variable,
                       variable = ifelse(round_value != 0, round_value*round(variable/round_value), variable)) %>%
                distinct(),
              by = c("arrondissement", "year")) %>%
    mutate(variable = ifelse(is.na(variable), NA, variable),
           variable = ifelse(dep %in% excluded_deps, NA, variable),
           variable = as.factor(variable)) %>%
    filter(year %in% years)
}
share_map = function(num, den, round_value, palette, file) {
  plot_data = plot_data_creator(analysis_data %>%
                                  mutate(variable = 100*.data[[num]]/.data[[den]],
                                         variable = ifelse((!is.finite(variable)), NA, variable),
                                         round_value = round_value),
                                convenient_years2, dep_missing_historical)
  plot_sf_filled(plot_data, palette, legend = "Share (%)", save_path = paste0(fig_dir, file))
}

# Political
plot_data = plot_data_creator(analysis_data %>%
                                mutate(variable = 10000*news_count/pop,
                                       round_value = 1),
                              convenient_years2, dep_missing_historical)
plot_sf_filled(plot_data,
               "YlGn",
               legend = "Number\n(per 10 000)",
               save_path = paste0(fig_dir, "map_political_count.png"))
plot_data = plot_data_creator(analysis_data %>%
                                mutate(variable = 100*news_poli/news_count,
                                       round_value = 20),
                              convenient_years2, dep_missing_historical)
plot_sf_filled(plot_data,
               "YlGn",
               legend = "Share (%)",
               save_path = paste0(fig_dir, "map_political_share.png"))

reg_data = analysis_data %>%
  mutate(density = pop/surf_km2,
         poli_share = 100*news_poli/news_count) %>%
  filter((!dep %in% dep_missing_historical),
         year %in% annuaire_years)
test1 = feols(poli_share ~ log(density) | year,
              cluster = ~ arrondissement,
              data = reg_data)
test2 = feols(poli_share ~ log(news_count) + log(density) | year,
              cluster = ~ arrondissement,
              data = reg_data)
models <- list("Share of political newspapers" = test1,
               "Share of political newspapers" = test2)
# tableau LaTeX écrit dans production
modelsummary(models,
             stars = TRUE,
             coef_map = c("log(news_count)" = "Number of newspapers (log)",
                          "log(density)" = "Population density (log)",
                          "news_value"),
             output = paste0(tab_dir, "reg_political_share_density.tex"))

# Cartes des parts politiques : voir le bloc FND avant les régressions
share_map("news_religious_spe", "news_count", 20, "PuRd", "map_religious_share.png")
share_map("news_worker_spe", "news_count", 10, "Oranges", "map_worker_share.png")
share_map("news_economic_spe", "news_count", 20, "Blues", "map_economic_share.png")
share_map("news_culture_spe", "news_count", 20, "Blues", "map_culture_share.png")

# Political prevalence
most_frequent = function(df) {
  df %>%
    rowwise() %>%
    mutate(
      variable = {
        vals <- c_across(c("news_monarchist_pol", "news_republican_pol", "news_socialist_pol"))
        vals[is.na(vals)] <- -Inf
        max_idx <- which(vals == max(vals))
        if (length(max_idx) > 1) {
          max_idx <- 4
        }
        c("2.Monarchist", "3.Republican", "1.Socialist", "4.Ties/NA")[max_idx]}) %>%
    ungroup() %>%
    mutate(round_value = 0)
}
shares3 = analysis_data %>%
  mutate(news_republican_pol = 100*news_republican_pol/news_poli,
         news_republican_pol = ifelse((!is.finite(news_republican_pol)), NA, news_republican_pol),
         news_monarchist_pol = 100*news_monarchist_pol/news_poli,
         news_monarchist_pol = ifelse((!is.finite(news_monarchist_pol)), NA, news_monarchist_pol),
         news_socialist_pol = 100*news_socialist_pol/news_poli,
         news_socialist_pol = ifelse((!is.finite(news_socialist_pol)), NA, news_socialist_pol))
plot_data = plot_data_creator(most_frequent(shares3), convenient_years2, dep_missing_historical)
plot_sf_filled(plot_data,
               "Set1",
               legend = "Political group",
               save_path = paste0(fig_dir, "map_mostfreq_count.png"))
# Political prevalence normalise
plot_data = plot_data_creator(shares3 %>%
                                group_by(year) %>%
                                mutate(news_republican_pol = (news_republican_pol - mean(news_republican_pol, na.rm = TRUE))/sd(news_republican_pol, na.rm = TRUE),
                                       news_monarchist_pol = (news_monarchist_pol - mean(news_monarchist_pol, na.rm = TRUE))/sd(news_monarchist_pol, na.rm = TRUE),
                                       news_socialist_pol = (news_socialist_pol - mean(news_socialist_pol, na.rm = TRUE))/sd(news_socialist_pol, na.rm = TRUE),
                                       news_republican_pol = ifelse(is.na(news_republican_pol), 0, news_republican_pol),
                                       news_monarchist_pol = ifelse(is.na(news_monarchist_pol), 0, news_monarchist_pol),
                                       news_socialist_pol = ifelse(is.na(news_republican_pol), 0, news_socialist_pol)) %>%
                                ungroup() %>%
                                most_frequent(),
                              convenient_years2, dep_missing_historical)
plot_sf_filled(plot_data,
               "Set1",
               legend = "Most over-represented\npolitical group",
               save_path = paste0(fig_dir, "map_mostfreqrelat_count.png"))


# Corrélations entre l'orientation politique des journaux et le vote, par arrondissement
# (political_votes_correlation.png), FND seule. Une observation = un arrondissement x une
# élection législative (1881-1914). Journaux : parts des groupes politiques parmi les
# journaux politiques de l'arrondissement (un journal à k catégories compte 1/k dans
# chacune ; les centristes comptent dans le dénominateur mais ne sont pas affichés), l'année
# de l'élection ou, à défaut, l'année voisine (1913 pour 1914). Monarchistes = monarchistes, orléanistes,
# légitimistes et bonapartistes. Votes : parts Cagé-Piketty (regroupements de
# political_map.csv, qui se recoupent : les monarchistes sont aussi conservateurs, les
# radicaux-socialistes républicains et socialistes). Arrondissements de
# dep_missing exclus, et ceux sans journal politique cette année-là. Couleur : corrélation de
# Pearson, sans effet fixe ; étoiles : test du coefficient d'une régression simple, erreurs
# groupées par arrondissement.
cv_news_groups = c(socialist = "Socialist", republican = "Republican", centrist = "Centrist",
                   nationalist = "Nationalist", conservative = "Conservative", monarchist = "Monarchist",
                   orleanist = "Monarchist", legitimist = "Monarchist", bonapartist = "Monarchist")
cv_votes = controls %>%
  filter(!is.na(votants), votants > 0, !is.na(arrondissement_code_2014), arrondissement_code_2014 != "") %>%
  group_by(arrondissement = arrondissement_code_2014, dep = department_code_2014, election = year) %>%
  summarise(across(c(pol_socialiste, pol_republicain, pol_nationaliste, pol_conservateur, pol_monarchiste),
                   ~ 100 * sum(.x * votants, na.rm = TRUE) / sum(votants)),
            .groups = "drop") %>%
  filter(!dep %in% dep_missing)
cv_news = function(d, base) {
  yrs = sort(unique(d$year))
  pick = sapply(unique(cv_votes$election), function(e) {
    k = yrs[abs(yrs - e) <= 1]; if (length(k)) k[which.min(abs(k - e))] else NA })
  map = data.frame(election = unique(cv_votes$election), year = pick) %>% filter(!is.na(year))
  d %>%
    inner_join(map, by = "year") %>%
    separate_rows(cat, sep = " *; *") %>%
    filter(cat %in% names(cv_news_groups)) %>%
    distinct(id, election, com_2014, w, cat) %>%
    group_by(id, election, com_2014) %>% mutate(w = w / n()) %>% ungroup() %>%
    mutate(group = cv_news_groups[cat]) %>%
    inner_join(communes %>% select(com_2014, arrondissement = arrondissement_code_2014), by = "com_2014") %>%
    group_by(arrondissement, election, group) %>% summarise(n = sum(w), .groups = "drop") %>%
    group_by(arrondissement, election) %>% mutate(share = 100 * n / sum(n)) %>% ungroup() %>%
    select(-n) %>%
    pivot_wider(names_from = group, values_from = share, values_fill = 0) %>%
    mutate(base = base)
}
cv_data = cv_news(fnd %>% distinct(newspaper_id, year, .keep_all = TRUE) %>%
                    transmute(id = newspaper_id, year = as.integer(year), com_2014, w = 1, cat = pol_categories), "FND") %>%
  inner_join(cv_votes, by = c("arrondissement", "election"))
cv_news_vars = c("Socialist", "Republican", "Nationalist", "Conservative", "Monarchist")
cv_vote_vars = c("Socialist" = "pol_socialiste", "Republican" = "pol_republicain", "Nationalist" = "pol_nationaliste",
                 "Conservative" = "pol_conservateur", "Monarchist" = "pol_monarchiste")
# year_fe = TRUE : variables centrées sur leur moyenne de l'année d'élection (corrélations
# nettes des effets fixes année, political_votes_correlation_yearfe.png) ; étoiles tirées de
# la régression avec effet fixe année, erreurs groupées par arrondissement.
cv_cell = function(b, nv, vv, year_fe) {
  d = data.frame(arrondissement = cv_data$arrondissement, election = cv_data$election,
                 x = cv_data[[nv]], y = cv_data[[cv_vote_vars[[vv]]]])[cv_data$base == b, ] %>%
    filter(!is.na(x), !is.na(y))
  if (year_fe) d = d %>% group_by(election) %>% mutate(x = x - mean(x), y = y - mean(y)) %>% ungroup()
  fit = if (year_fe) feols(y ~ x | election, data = d, cluster = ~arrondissement) else
    feols(y ~ x, data = d, cluster = ~arrondissement)
  data.frame(base = b, news = nv, vote = vv, r = cor(d$x, d$y), p = pvalue(fit)[["x"]])
}
plot_cv = function(year_fe, file) {
  cells = expand.grid(base = "FND", news = cv_news_vars, vote = names(cv_vote_vars),
                      stringsAsFactors = FALSE) %>%
    pmap_dfr(function(base, news, vote) cv_cell(base, news, vote, year_fe)) %>%
    mutate(stars = case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ ""),
           label = paste0(sprintf("%.2f", r), "\n", stars),
           news = factor(paste("% News.", news), levels = paste("% News.", cv_news_vars)),
           vote = factor(paste("% Votes.", vote), levels = rev(paste("% Votes.", names(cv_vote_vars)))))
  p = ggplot(cells, aes(x = news, y = vote, fill = r)) +
    geom_tile(color = "white", linewidth = 0.8) +
    geom_text(aes(label = label), size = 3.8, lineheight = 0.85) +
    scale_fill_gradient2(low = "#E8635A", mid = "white", high = "#4A80C4", midpoint = 0,
                         limits = c(-1, 1), name = "Correlation") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(filename = paste0(fig_dir, file), plot = p, width = 7.5, height = 5.2, dpi = 300, bg = "white")
  invisible(cells)
}
cv_cells = plot_cv(FALSE, "political_votes_correlation.png")
cv_cells_fe = plot_cv(TRUE, "political_votes_correlation_yearfe.png")

# Cartes des parts de journaux par groupe politique, par arrondissement, FND seule
# (map_{republican,conservative,monarchist,nationalist,socialist}_share.png). Quatre années
# couvrant toute la période de la FND : 1880, 1891, 1902, 1913. Part du groupe parmi les
# journaux politiques de l'arrondissement (centristes compris au dénominateur) ; un journal
# à plusieurs orientations est réparti à parts égales ; Monarchist regroupe monarchistes,
# orléanistes, légitimistes et bonapartistes (comme dans political_votes_correlation.png).
# Gris foncé : ancien département de la Seine (75, 92, 93, 94) ; gris moyen : arrondissement
# sans journal politique cette année-là. Alsace-Moselle hors du fond de carte.
polmap_years = c(1880, 1891, 1902, 1913)
polmap_bins = c("0", "0–20", "20–40", "40–60", "60–80", "80–100", "No political newspaper", "Missing data")
polmap_shares = fnd %>% distinct(newspaper_id, year, .keep_all = TRUE) %>%
  transmute(id = newspaper_id, year = as.integer(year), com_2014, cat = pol_categories) %>%
  filter(year %in% polmap_years) %>%
  separate_rows(cat, sep = " *; *") %>%
  filter(cat %in% names(cv_news_groups)) %>%
  distinct(id, year, com_2014, cat) %>%
  group_by(id, year) %>% mutate(w = 1 / n()) %>% ungroup() %>%
  mutate(group = cv_news_groups[cat]) %>%
  inner_join(communes %>% select(com_2014, arrondissement = arrondissement_code_2014), by = "com_2014") %>%
  group_by(arrondissement, year, group) %>% summarise(n = sum(w), .groups = "drop") %>%
  group_by(arrondissement, year) %>% mutate(share = 100 * n / sum(n)) %>% ungroup()
plot_polmap = function(g, palette, file) {
  pal = setNames(c(RColorBrewer::brewer.pal(7, palette)[1:6], "gray78", "gray45"), polmap_bins)
  map_g = density_sf %>% select(arrondissement, geometry) %>%
    crossing(year = polmap_years) %>%
    left_join(polmap_shares %>% group_by(arrondissement, year) %>%
                summarise(any_pol = TRUE, share = sum(share[group == g]), .groups = "drop"),
              by = c("arrondissement", "year")) %>%
    mutate(dep = str_sub(arrondissement, 1, 2),
           bin = case_when(dep %in% dep_missing_historical ~ "Missing data",
                           is.na(any_pol) ~ "No political newspaper",
                           share == 0 ~ "0", share <= 20 ~ "0–20", share <= 40 ~ "20–40",
                           share <= 60 ~ "40–60", share <= 80 ~ "60–80", TRUE ~ "80–100"),
           bin = factor(bin, levels = polmap_bins)) %>%
    st_as_sf()
  p = ggplot(map_g) +
    geom_sf(aes(fill = bin), color = "white", linewidth = 0.08, show.legend = TRUE) +
    facet_wrap(~year, ncol = 2) +
    scale_fill_manual(values = pal, drop = FALSE, name = "Share of political newspapers (%)") +
    guides(fill = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5,
                               label.position = "bottom", keywidth = unit(1.8, "lines"))) +
    theme_void(base_size = 12) +
    theme(legend.position = "bottom",
          strip.text = element_text(size = 12, face = "bold", margin = margin(b = 4)),
          legend.title = element_text(size = 10, color = "gray25"),
          legend.text = element_text(size = 8, color = "gray25"),
          legend.spacing.x = unit(2, "pt"),
          plot.margin = margin(5, 5, 5, 5))
  ggsave(filename = paste0(fig_dir, file), plot = p, width = 10, height = 10.5, dpi = 300, bg = "white")
}
plot_polmap("Republican", "Greens", "map_republican_share.png")
plot_polmap("Conservative", "Blues", "map_conservative_share.png")
plot_polmap("Monarchist", "Purples", "map_monarchist_share.png")
plot_polmap("Nationalist", "YlOrBr", "map_nationalist_share.png")
plot_polmap("Socialist", "Reds", "map_socialist_share.png")

# Regressions #####

# Tableau D.2 : composition politique de la presse et vote (reg_votes_newspapers.tex). Mêmes
# observations que political_votes_correlation.png (FND, arrondissement x élection, journaux
# de l'année de l'élection ou de l'année voisine, sans interpolation). Variables de vote :
# républicain, conservateur, socialiste. Régresseurs : nombre de journaux (log, tous les
# journaux de la FND) et parts de journaux conservateurs (conservateurs et monarchistes,
# comme les votes conservateurs de Cagé-Piketty, qui comprennent les monarchistes) et
# socialistes parmi les journaux politiques ; catégorie omise : républicains, centristes et
# nationalistes. La part républicaine n'est pas incluse : avec les parts conservatrice et
# socialiste elle fait presque 100 % (corrélation de -0,77 avec la part conservatrice), ce qui
# rendait ses coefficients et ceux de la part conservatrice impossibles à lire. Pondérer par
# le nombre de journaux politiques ne change presque rien (10 % des observations n'ont qu'un
# journal politique). Pour chaque vote : sans effet fixe, effet fixe année, effets fixes
# arrondissement et année. Erreurs groupées par arrondissement.
d2_count = fnd %>% distinct(newspaper_id, year, .keep_all = TRUE) %>%
  inner_join(communes %>% select(com_2014, arrondissement = arrondissement_code_2014), by = "com_2014") %>%
  count(arrondissement, year = as.integer(year), name = "news_count")
d2_data = cv_data %>%
  mutate(year = ifelse(election == 1914, 1913L, election)) %>%
  left_join(d2_count, by = c("arrondissement", "year")) %>%
  mutate(l_news = log(news_count), news_cons = Conservative + Monarchist, news_rep = Republican, news_soc = Socialist)
d2_x = c(l_news = "News. Count (log)", news_cons = "News. (\\%) Conservative",
         news_soc = "News. (\\%) Socialist")
d2_y = c(pol_republicain = "Republican \\%", pol_conservateur = "Conservative \\%", pol_socialiste = "Socialist \\%")
d2_fit = function(y, fe, w = NULL) {
  f = as.formula(paste(y, "~", paste(names(d2_x), collapse = " + "), if (fe != "") paste("|", fe)))
  feols(f, data = d2_data, cluster = ~arrondissement, weights = w)
}
d2_models = unlist(lapply(names(d2_y), function(y)
  list(d2_fit(y, ""), d2_fit(y, "election"), d2_fit(y, "arrondissement + election"))), recursive = FALSE)
k = length(d2_models)
d2_row = function(lab, x) paste0(lab, " & ", paste(x, collapse = " & "), " \\\\")
d2_body = unlist(lapply(names(d2_x), function(v) c(
  d2_row(d2_x[[v]], sapply(d2_models, function(m) paste0(sprintf("%.3f", coef(m)[[v]]), reg_stars(pvalue(m)[[v]])))),
  d2_row("", sapply(d2_models, function(m) sprintf("(%.3f)", se(m)[[v]]))), "[0.5em]")))
d2_fe_year = rep(c("", "\\ding{51}", "\\ding{51}"), 3)
d2_fe_arr = rep(c("", "", "\\ding{51}"), 3)
d2_wr2 = sapply(d2_models, function(m) if (length(m$fixef_vars)) sprintf("%.3f", fitstat(m, "wr2")[[1]]) else "")
tex_con = file(paste0(tab_dir, "reg_votes_newspapers.tex"), open = "w", encoding = "UTF-8")
writeLines(c(
  "\\begin{table}[!htbp]\\centering",
  "\\def\\sym#1{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
  "\\caption{Local Newspaper Political Composition and Voting Patterns}",
  "\\footnotesize",
  "\\begin{threeparttable}",
  paste0("\\begin{tabular}{l*{", k, "}{c}}"),
  "\\hline\\hline",
  paste0(" & ", paste0("\\multicolumn{3}{c}{", d2_y, "}", collapse = " & "), " \\\\"),
  "\\cline{2-4} \\cline{5-7} \\cline{8-10}",
  d2_row("", paste0("(", 1:k, ")")),
  "\\hline",
  head(d2_body, -1),
  "\\hline",
  d2_row("Mean outcome", sprintf("%.1f", sapply(d2_models, function(m) mean(d2_data[[as.character(m$fml[[2]])]][obs(m)])))),
  "\\hline",
  d2_row("Year FE", d2_fe_year),
  d2_row("\\textit{Arrondissement} FE", d2_fe_arr),
  "\\hline",
  d2_row("Observations", format(sapply(d2_models, nobs), big.mark = ",")),
  d2_row("R2", sprintf("%.3f", sapply(d2_models, function(m) fitstat(m, "r2")[[1]]))),
  d2_row("Within R2", d2_wr2),
  "\\hline\\hline",
  "\\end{tabular}",
  "\\begin{tablenotes}",
  "\\tiny",
  paste0("\\item \\textit{Notes:} Observations are at the \\textit{arrondissement} $\\times$ legislative election level (",
         paste(sort(unique(d2_data$election)), collapse = ", "), "), for \\textit{arrondissements} with at least one political newspaper in the \\textit{FND} in the election year (1913 for the 1914 election). ",
         "The outcomes are the Republican, Conservative and Socialist vote shares at the election. ",
         "Newspaper shares are computed among political newspapers; newspapers with several orientations are split equally across them. Conservative newspapers include Monarchist ones, as Conservative votes include Monarchist candidates. The omitted category is Republican, Centrist and Nationalist newspapers. ",
         "Standard errors are reported in parentheses and are clustered at the \\textit{arrondissement} level. Source: \\textit{FND}. \\sym{*} \\(p<0.10\\), \\sym{**} \\(p<0.05\\), \\sym{***} \\(p<0.01\\)."),
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\label{tab:votes_newspapers}",
  "\\end{table}"), tex_con)
close(tex_con)

# Tableau D.3 : même famille politique dans la presse et dans les votes (reg_votes_same_group.tex).
# Données de D.2 empilées par famille : une observation par arrondissement x élection x famille
# (républicains, conservateurs, socialistes). Variable expliquée : part des votes de la
# famille ; régresseurs : part des journaux politiques de la même famille (conservateurs avec
# les monarchistes, comme en D.2) et nombre de journaux (log). Effets fixes : famille ;
# famille x élection ; famille x élection et famille x arrondissement. Erreurs groupées par
# arrondissement.
d3_groups = c(Republican = "pol_republicain", Conservative = "pol_conservateur", Socialist = "pol_socialiste")
d3_news = c(Republican = "news_rep", Conservative = "news_cons", Socialist = "news_soc")
d3_data = bind_rows(lapply(names(d3_groups), function(g) d2_data %>%
  transmute(arrondissement, election, l_news, family = g,
            vote = .data[[d3_groups[[g]]]], news_same = .data[[d3_news[[g]]]])))
d3_fe = c("family", "family^election", "family^election + family^arrondissement")
d3_models = lapply(d3_fe, function(fe)
  feols(as.formula(paste("vote ~ news_same + l_news |", fe)), data = d3_data, cluster = ~arrondissement))
d3_x = c(news_same = "News. (\\%) same family", l_news = "News. Count (log)")
k = length(d3_models)
d3_body = unlist(lapply(names(d3_x), function(v) c(
  d2_row(d3_x[[v]], sapply(d3_models, function(m) paste0(sprintf("%.3f", coef(m)[[v]]), reg_stars(pvalue(m)[[v]])))),
  d2_row("", sapply(d3_models, function(m) sprintf("(%.3f)", se(m)[[v]]))), "[0.5em]")))
tex_con = file(paste0(tab_dir, "reg_votes_same_group.tex"), open = "w", encoding = "UTF-8")
writeLines(c(
  "\\begin{table}[!htbp]\\centering",
  "\\def\\sym#1{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
  "\\caption{Newspaper Share and Vote Share of the Same Political Group}",
  "\\small",
  "\\begin{threeparttable}",
  paste0("\\begin{tabular}{l*{", k, "}{c}}"),
  "\\hline\\hline",
  paste0(" & \\multicolumn{", k, "}{c}{Vote share of the family (\\%)} \\\\"),
  paste0("\\cline{2-", k + 1, "}"),
  d2_row("", paste0("(", 1:k, ")")),
  "\\hline",
  head(d3_body, -1),
  "\\hline",
  d2_row("Mean outcome", sprintf("%.1f", sapply(d3_models, function(m) mean(d3_data$vote[obs(m)])))),
  "\\hline",
  d2_row("Family FE", c("\\ding{51}", "", "")),
  d2_row("Family $\\times$ Year FE", c("", "\\ding{51}", "\\ding{51}")),
  d2_row("Family $\\times$ \\textit{Arrondissement} FE", c("", "", "\\ding{51}")),
  "\\hline",
  d2_row("Observations", format(sapply(d3_models, nobs), big.mark = ",")),
  d2_row("R2", sprintf("%.3f", sapply(d3_models, function(m) fitstat(m, "r2")[[1]]))),
  d2_row("Within R2", sprintf("%.3f", sapply(d3_models, function(m) fitstat(m, "wr2")[[1]]))),
  "\\hline\\hline",
  "\\end{tabular}",
  "\\begin{tablenotes}",
  "\\tiny",
  paste0("\\item \\textit{Notes:} Observations are at the \\textit{arrondissement} $\\times$ legislative election $\\times$ political family level, for the Republican, Conservative and Socialist families. ",
         "The sample is the one of Table \\ref{tab:votes_newspapers}. The outcome is the vote share of the family at the election; the main regressor is the share of political newspapers of the same family in the \\textit{FND} in the election year (1913 for the 1914 election). ",
         "Newspapers with several orientations are split equally across them. Conservative newspapers include Monarchist ones. ",
         "Standard errors are reported in parentheses and are clustered at the \\textit{arrondissement} level. Source: \\textit{FND}. \\sym{*} \\(p<0.10\\), \\sym{**} \\(p<0.05\\), \\sym{***} \\(p<0.01\\)."),
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  "\\label{tab:same_same}",
  "\\end{table}"), tex_con)
close(tex_con)
