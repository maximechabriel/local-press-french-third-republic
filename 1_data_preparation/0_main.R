
# IMPORTS #####

library(dplyr)
library(stringr)
library(stringi)
library(tidyr)
library(stringdist)
library(ggplot2)
library(zoo)
library(rstudioapi)
library(progress)
library(haven)
library(foreign)
library(fuzzyjoin)
library(sf)
library(ggthemes)
library(purrr)
library(data.table)
library(fixest)
library(modelsummary)
library(broom)
library(sandwich)
library(lmtest)
library(tidyr)
library(reshape2)
library(multiwayvcov)
library(readr)
library(parallel)

# PATH #####

# The Replication/ folder, found from this file's location: in RStudio from the open
# editor, with Rscript from the --file argument, otherwise from the working directory.
this_file = tryCatch(getSourceEditorContext()$path, error = function(e) "")
if (!nzchar(this_file)) {
  file_arg = grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  this_file = if (length(file_arg)) normalizePath(sub("^--file=", "", file_arg[1])) else getwd()
}
wd_path = sub("(.*Replication).*", "\\1", gsub("\\\\", "/", this_file))

setwd(wd_path)

# PARALLEL #####

# How many cores the parallel steps use (1b and 3a for the political regexes, 1c to read
# the election files). One less than the machine has, so it stays usable; cap is the
# number of pieces of work there are to share, when that is smaller. Set it to 1 to run
# everything on a single core.
n_workers <- function(cap = Inf) {
  max(1, min(parallel::detectCores() - 1, cap, na.rm = TRUE))
}

# FUNCTIONS #####

# Function to harmonise name formats for both the pla and the annuaire

clean_title <- function(text) {
  text %>%
    tolower() %>%
    iconv(., from = "UTF-8", to = "ASCII//TRANSLIT") %>% 
    ifelse(. == "", NA, .) %>%
    gsub("[^A-Za-z0-9]", " ", .) %>% 
    gsub("(?:(?<=^)|(?<=\\s)|(?<=\\() )(l(?:es?|a)?)(?=$|\\s|\\))", " ", ., perl=TRUE) %>%
    gsub("\\s+", " ", .) %>% 
    trimws() %>% 
    ifelse(. == "", NA, .)
}

clean_ville <- function(ville) {
  ville %>% 
    tolower() %>%
    iconv(from = "UTF-8", to = "ASCII//TRANSLIT") %>% 
    gsub("[^A-Za-z0-9]", " ", .) %>% 
    gsub("(^| )saint(^| )", " st ", .) %>% 
    gsub("(^| )sainte(^| )", " st ", .) %>% 
    gsub("(?:(?<=^)|(?<=\\s)|(?<=\\() )(l(?:es?|a)?)(?=$|\\s|\\))", " ", ., perl=TRUE) %>%
    gsub("\\s+", " ", .) %>% 
    trimws() %>% 
    ifelse(. == "", NA, .)
}

# CROSS-YEAR NEWSPAPER IDENTIFICATION #####

# The cross-year loops of 1b and 2 are sequential and stateful by nature: the group of
# the id being walked grows as merges happen, the candidate search reads the table as it
# then stands, and slice_head(n = 1) picks by current row order. The walk is therefore
# kept exactly as it was -- same id order, same year order, same state and same decision
# at every step -- and the SAME temp_id vector comes out. Checked against the original
# loop on the real data: identical, row for row (see PARALLELISATION.md).
#
# What is removed is the four full-table passes each iteration did, which is where the
# hours went (about 26,590 ids x several passes over 100,319 rows in 1b):
#   filter(temp_id == i)         -> rows_of / the `alive` index, kept up to date
#   filter(grepl(deps, dep_num)) -> rows_by_dep, built once
#   filter(year == y)            -> rows_by_year, built once
#   mutate(ifelse(...))          -> only the rows that actually move are written
#
# Two details of the original are load-bearing and reproduced on purpose:
#  - temp2 is built ONCE, before the year loop, while cross_filled_db is mutated inside
#    it, so temp2 carries STALE temp_ids across the years of one iteration. The candidate
#    an iteration finds can therefore be an id no row carries any more, in which case the
#    merge moves nothing.
#  - with coms empty the commune pattern is "" and grepl("", x) is TRUE for every x, so
#    an entry with no commune matches EVERY commune and links on its title alone.

#
# prefer_ids: script 2's "we update ids by giving priority to the issns". Its loop sets
# new_id = ifelse(candidate %in% unique_issns, candidate, i), so when the candidate is an
# ISSN the merge runs the OTHER way and the group takes the candidate's id. Pass the
# num_issn column there; leave it NULL for 1b, whose loop always uses new_id = i.
cross_year_ids_exact <- function(ids, clean_titre, year, com, dep_num, progress = TRUE,
                                 prefer_ids = NULL) {
  ids = as.character(ids)
  n = length(ids)
  # unique_issns in script 2 is unique(num_issn_pla), NA included: a candidate that is NA
  # would test TRUE against it, but a candidate id is never NA, so only the real values
  # matter here.
  prefer_set = if (is.null(prefer_ids)) character(0) else unique(as.character(prefer_ids))
  cur = ids                                  # the current temp_id a row (the loop mutates this)
  yr_chr = as.character(year)
  yr_num = suppressWarnings(as.numeric(yr_chr))
  years = sort(unique(yr_num))

  com_chr = as.character(com)
  dep_chr = as.character(dep_num)
  com_ok = !is.na(com_chr) & com_chr != "NA"           # the loop's filter(!is.na(com)) uses the
  com_na = is.na(com_chr)                              # raw NA, "NA" the string passes it
  dep_ok = !is.na(dep_chr) & dep_chr != "NA"

  # the ";"-split values a row, once
  com_split = strsplit(ifelse(com_ok, com_chr, ""), ";", fixed = TRUE)
  dep_split = strsplit(ifelse(dep_ok, dep_chr, ""), ";", fixed = TRUE)

  # rows a département token, for the loop's grepl(paste(deps, collapse="|"), dep_num).
  # That regex matches a row when any of the id's dep tokens occurs ANYWHERE in the row's
  # dep_num string, so the index is built on the same "token occurs in string" relation.
  dep_tokens = sort(unique(unlist(dep_split, use.names = FALSE)))
  dep_tokens = dep_tokens[dep_tokens != ""]
  rows_by_dep = vector("list", length(dep_tokens))
  names(rows_by_dep) = dep_tokens
  cand_rows = which(!com_na)                 # the loop's temp2 starts from filter(!is.na(com))
  for (tk in dep_tokens) {
    hit = grepl(tk, dep_chr[cand_rows], fixed = TRUE)
    rows_by_dep[[tk]] = cand_rows[hit]
  }

  # rows a year, among the candidate rows
  rows_by_year = split(cand_rows, yr_chr[cand_rows])

  # rows an id, kept up to date as ids merge
  rows_of = split(seq_len(n), cur)
  alive = new.env(hash = TRUE, parent = emptyenv())
  for (k in names(rows_of)) assign(k, rows_of[[k]], envir = alive)

  unique_ids = unique(ids)                   # the loop's walk order
  pb = if (progress && requireNamespace("progress", quietly = TRUE)) {
    progress::progress_bar$new(total = length(unique_ids),
      format = "[:bar] :percent | :current/:total titres | ETA: :eta")
  } else NULL

  for (i in unique_ids) {
    if (!is.null(pb)) pb$tick()
    if (!exists(i, envir = alive, inherits = FALSE)) next   # ids disappear dynamically
    ri = get(i, envir = alive, inherits = FALSE)

    # deps, coms, titres of the CURRENT group, in first-appearance order as unique() gives
    deps = unique(unlist(dep_split[ri[dep_ok[ri]]], use.names = FALSE))
    deps = deps[deps != ""]
    if (length(deps) == 0) next
    coms = unique(unlist(com_split[ri[com_ok[ri]]], use.names = FALSE))
    coms = coms[coms != ""]
    titres = unique(clean_titre[ri])

    ya = unique(yr_num[ri])
    ytf = c(ya + 1, ya + 2, ya - 1, ya - 2)
    ytf = ytf[!(ytf %in% ya)]
    ytf = ytf[ytf %in% years]
    if (length(ytf) == 0) next

    # temp2: the candidate rows of these départements (union over the id's dep tokens).
    # IMPORTANT: the original builds temp2 ONCE, before the year loop, and mutates
    # cross_filled_db inside it, so temp2 carries STALE temp_ids across the years of one
    # iteration. The snapshot of the ids is taken here for the same reason.
    t2 = unique(unlist(rows_by_dep[intersect(deps, dep_tokens)], use.names = FALSE))
    if (length(t2) == 0) next
    t2_id = cur[t2]                          # the stale ids temp2 holds

    # the loop's com_match: paste(coms, collapse="|") as a regex. With coms empty the
    # pattern is "" and grepl("", x) is TRUE for every x, so every commune matches.
    com_pat = paste(coms, collapse = "|")
    com_any = length(coms) == 0

    for (y in ytf) {
      ry = rows_by_year[[as.character(y)]]
      if (is.null(ry)) next
      sel = t2 %in% ry
      t3 = t2[sel]
      if (length(t3) == 0) next

      # The original scores the rows of
      #   distinct(clean_titre, com, id) |> separate_rows(com) |> crossing(titres)
      # so there is one scored row a (title, single commune, id, group title). Build the
      # same rows: one a (candidate row, one of its communes).
      cid = t2_id[sel]
      cti = clean_titre[t3]
      nco = lengths(com_split[t3])
      nco[nco == 0] = 1L                     # a row with no commune still yields one row
      ex_i  = rep(seq_along(t3), nco)
      ex_co = unlist(lapply(com_split[t3], function(v) if (length(v)) v else NA_character_),
                     use.names = FALSE)
      ex_id = cid[ex_i]
      ex_ti = cti[ex_i]

      # distinct() on (clean_titre, com, id): one scored row a distinct triple
      k3 = paste(ex_ti, ex_co, ex_id, sep = "\r")
      u3 = !duplicated(k3)
      ex_co = ex_co[u3]; ex_id = ex_id[u3]; ex_ti = ex_ti[u3]

      # the title distance, once a distinct (candidate title, group title) pair, then the
      # minimum over the group's titles -- crossing() pairs every title with every row and
      # filter(score == min(score)) keeps the best, so the min is what decides
      ut = unique(ex_ti)
      d = outer(ut, titres, function(a, b) stringdist::stringdist(a, b, method = "jw"))
      best_t = apply(d, 1, function(v) suppressWarnings(min(v, na.rm = TRUE)))
      td = best_t[match(ex_ti, ut)]

      cm = if (com_any) rep(TRUE, length(ex_co)) else
        !is.na(ex_co) & grepl(com_pat, ex_co)

      score = td + (!cm) * 0.5
      keep = which(!is.na(score) & score < 0.15)
      if (length(keep) == 0) next
      keep = keep[score[keep] == min(score[keep])]

      # crossing() SORTS its output, by the data frame's columns in order and as
      # characters: clean_titre, then com, then id. distinct(id) |> slice_head(n = 1) then
      # takes the first id in THAT order, which is why "1114" can win over "40".
      ord = order(ex_ti[keep], ex_co[keep], ex_id[keep], method = "radix")
      candidate = ex_id[keep][ord][1]
      if (is.na(candidate)) next

      # mutate(id = ifelse(id %in% c(candidate, i), new_id, id)) on the LIVE table: every
      # row whose current id is the candidate or i takes new_id. new_id is i, except in
      # script 2 where an ISSN candidate keeps its own id and the merge runs the other
      # way. The candidate may be a stale id that no row carries any more, in which case
      # that side contributes nothing.
      new_id = if (candidate %in% prefer_set) candidate else i
      if (!identical(candidate, i)) {
        keep_id  = new_id
        other_id = if (identical(new_id, i)) candidate else i
        rk = if (exists(keep_id, envir = alive, inherits = FALSE))
          get(keep_id, envir = alive, inherits = FALSE) else integer(0)
        ro = if (exists(other_id, envir = alive, inherits = FALSE))
          get(other_id, envir = alive, inherits = FALSE) else integer(0)
        if (length(ro)) {
          cur[ro] = keep_id
          rk = sort(c(rk, ro))
          assign(keep_id, rk, envir = alive)
          rm(list = other_id, envir = alive)
        }
      }
      # The original does NOT re-read temp1 here, and has no early exit: deps, coms,
      # titres, ya and temp2 keep the values computed before the year loop, and the
      # remaining years are tried with them even when the merge moved rows away from i.
      # temp1 is re-read from the table at the TOP of the next id's iteration only, so
      # deps, coms, titres and temp2 are NOT refreshed here: within one iteration the
      # original keeps the values it computed before its year loop.
    }
  }
  cur
}

# FUZZY PATTERN MATCHING #####

# Same result as the scripts' match_patterns(): a row matches a pattern when the pattern
# is in its text (fuzzily, max.distance = 1), the text carries neither "anti<pat>" nor
# "contr<pat>", and the pattern is not just the name of a town of that département-year.
#
# agrepl() is the cost: 4 approximate scans a pattern, about 85 patterns, run twice in 3a
# over 200k rows. Three changes, none of them touching the result:
#
#  - The text and the town names are deduplicated SEPARATELY, because they repeat at very
#    different rates. The panel holds about 100k distinct texts but only ~3.7k distinct
#    town-name strings, one a département-year. Deduplicating the pair of them together
#    (text + town names) would keep ~100k town scans; apart, it keeps ~3.7k.
#  - That matters because the town-name strings are long (up to ~1300 characters against
#    ~18 for a title), and agrepl() over them costs some 40 times what a title costs. The
#    town scan, not the text scan, was the bulk of the work.
#  - The patterns are independent of one another, so they are spread over the cores.
match_patterns_fast <- function(pattern, patterns, local_name_matches, cl = NULL) {
  n = length(pattern)
  lnm = if (length(local_name_matches) == 1L) rep(local_name_matches, n) else local_name_matches
  stopifnot(length(lnm) == n)

  # the texts, once each
  ut = unique(pattern)
  it = match(pattern, ut)
  # the town-name strings, once each (far fewer, and far longer)
  ul = unique(lnm)
  il = match(lnm, ul)

  scan_one <- function(pat, ut, ul) {
    txt_hit = agrepl(pat, ut, max.distance = 1) &
      !agrepl(paste0("anti", pat), ut, max.distance = 1) &
      !agrepl(paste0("contr", pat), ut, max.distance = 1)
    list(txt = txt_hit, town = agrepl(pat, ul, max.distance = 1))
  }

  res = if (!is.null(cl)) {
    parallel::parLapply(cl, patterns, scan_one, ut = ut, ul = ul)
  } else {
    lapply(patterns, scan_one, ut = ut, ul = ul)
  }
  setNames(lapply(res, function(r) r$txt[it] & !r$town[il]), patterns)
}

# RUN #####

# Runs the whole pipeline, in order: each script reads what the previous ones wrote.
source("1_data_preparation/1a_pla_cleanup.R", encoding = "UTF-8")
source("1_data_preparation/1b_fnd_cleanup.R", encoding = "UTF-8")
source("1_data_preparation/1c_controls_cleanup.R", encoding = "UTF-8")
source("1_data_preparation/2_matching_fnd_pla.R", encoding = "UTF-8")
source("2_analysis/4_analysis.R", encoding = "UTF-8")
