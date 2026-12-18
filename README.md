# Local Newspapers in Third Republic France: Two Harmonized Datasets, 1871–1914

Maxence Castiello, Maxime Chabriel

The data paper (draft) of this project can be found [here](https://maximechabriel.github.io/local-press-french-third-republic/CASTIELLO_CHABRIEL_2026.pdf) and its online appendix [here](https://maximechabriel.github.io/local-press-french-third-republic/online_appendix.html).

We do not have a DOI yet, but please make sure to reference our work with a link to this project if you use any of our data. ❤️

Despite the central role of local newspapers in French society and politics during the Third Republic, systematic data on the press of this period have been lacking. We construct two complementary panel datasets of French local newspapers for 1871–1914, together with a crosswalk linking them, drawing on (i) an online inventory of publications and (ii) annual press directories. The datasets cover about 19,000 titles geolocated at the municipality level, recording detailed information such as founding date, frequency, political leaning, circulation, prices and key personnel. These datasets open new avenues for research into the geography, institutional structure, and political economy of the French press at a fine geographic scale. We present some insights into the potential applications underlying these datasets, documenting the temporal dynamics and spatial disparities of the newspaper market and studying the relationship between local newspaper supply and electoral results.

## Overview

|  | **Database 1: PLA** | **Database 2: FND** |
|---|---|---|
| *Type of database* | Searchable catalog | Structured directory |
| *Primary source name* | *Presse locale ancienne* | *Annuaire de la presse française* |
| *Primary source type* | Bibliographic research | Historical directories |
| *Unit of observation* | Newspaper × Year | Newspaper × Year |
| *Temporal dimension* | Mostly time-invariant | Time-varying (annual) |
| *Time coverage* | 1871-1914 | 1879-1913 |
| *Geographic information* | Municipality | Municipality |

Geographically, our datasets cover metropolitan France except Alsace-Moselle and the former Seine *département* (which includes Paris), with all locations harmonized to the 2014 municipal boundaries.

Given the share of unmatched observations, we advise against pooling both datasets, as this would double-count newspapers that appear in both sources but could not be matched. Instead, we recommend using one of the two datasets as the reference sample, and relying on the crosswalk to supplement the matched observations with information from the other source.

## Variables in the Files

### PLA database

The dataset offers the most comprehensive snapshot of active newspapers across 80 *départements* in Metropolitan France between 1871 and 1914. It consists of panel data for a collection of 18,878 recorded newspapers over a period of up to 44 years.

Each observation represents a unique combination (`PLA_newspaper_mun_year_id`) of (i) the newspaper’s official ISSN (`num_issn`), (ii) the publication year (`year`), and (iii) the INSEE code of the municipality where the newspaper's edition was headquartered (`com_2014`); resulting in a total of 133,144 entries at the newspaper/year/city level.

A newspaper may be listed multiple times within the same year in the dataset, as newspapers occasionally relocated their headquarters with missing information on the timing of these changes. As a result, the city of publication cannot always be determined for a given year for these specific cases. To address this issue, the dataset includes a weight variable `weight_mun` that captures the probability that a newspaper was located in a given city in a given year.

Similarly to the issue underlying the location of publication, the publication frequency of newspaper titles may vary over time, with the exact timing of these changes being often missing in the original source. As a result, all values are kept when several frequencies are reported for the same year.

#### Panel characteristics

| Variable | Description | Values |
|---|---|---|
| `PLA_newspaper_mun_year_id` | Observation identifier (newspaper × year × municipality) | String |
| `year` | Year of observation (1871–1914) | Numeric |
| `com_2014` | INSEE municipality code (2014) | String |
| `libelle_2014` | INSEE municipality name (2014) | String |
| `department_code_2014` | INSEE département code (2014) | String |
| `libelle_bnf` | Municipality name in the BnF record | String |
| `department_code_bnf` | Département code in the BnF record | String |
| `d_dept_incomplete_PLA` | =1 if the département's inventory is incomplete | Numeric |
| `weight_mun` | Municipality weight | Numeric |
| `num_issn` | ISSN, or BnF record identifier (ARK) if ISSN missing | String |

#### Baseline characteristics

| Variable | Description | Values |
|---|---|---|
| `title_raw` | Original title | String |
| `title_clean` | Cleaned title | String |
| `subtitle_raw` | Original subtitle | String |
| `subtitle_clean` | Cleaned subtitle | String |
| `founding_year` | First year of publication | Numeric |
| `format` | Format of the publication | String |
| `frequency_raw` | Original publication frequency | String |
| `frequency_days` | Number of days between two issues | String |
| `digitized_link` | URL of the online repository of digitized copies | String |

#### Categories

| Variable | Description | Values |
|---|---|---|
| `geo_scope1` | Area of diffusion (simple), regex-based on title only | String |
| `geo_scope2` | Area of diffusion (elaborate), regex-based on title only | String |
| `geo_scope1_st` | Area of diffusion (simple), regex-based on title and subtitle | String |
| `geo_scope2_st` | Area of diffusion (elaborate), regex-based on title and subtitle | String |
| `pol_categories` | Political orientation(s), regex-based | String |
| `bnf_pol_categories` | Political orientation(s), BnF classification | String |
| `bnf_theme_categories` | Theme(s), BnF classification | String |
| `bnf_lang_categories` | Language(s), BnF classification | String |

### FND database

The dataset is derived from a series of 32 historical directories and consists of a panel of 16,828 unique newspapers, for a total of 104,080 observations at the newspaper × year level. Because each *Annuaire de la presse* was published in January and compiled from information collected during the previous year, we assign each edition to the preceding year. The panel therefore covers 1879 to 1913, with three missing years (1901, 1903 and 1905).

Additionally, we include information on advertising prices, but caution is warranted when using it, as the reporting format varies substantially, even within a single directory.

We also provide the circulation (`circulation`) of the newspapers, with a good coverage only for four editions.

#### Panel characteristics

| Variable | Description | Values |
|---|---|---|
| `FND_newspaper_year_id` | Observation identifier (newspaper × year × municipality) | String |
| `year` | Year of observation (edition year − 1; 1879–1913) | Numeric |
| `year_edition` | Year of the directory edition | String |
| `com_2014` | INSEE municipality code (2014) | String |
| `libelle_2014` | INSEE municipality name (2014) | String |
| `department_code_2014` | INSEE département code (2014) | String |
| `d_dept_outside_PLA` | =1 if the département is not covered by *PLA* | Numeric |
| `d_dept_incomplete_PLA` | =1 if the département's inventory is incomplete in *PLA* | Numeric |
| `libelle_annuaire` | Municipality name in the directory | String |
| `department_code_annuaire` | Département code in the directory | String |
| `department_name_annuaire` | Département name in the directory | String |
| `newspaper_id` | Newspaper identifier, constant across years | String |

#### Baseline characteristics

| Variable | Description | Values |
|---|---|---|
| `title_raw` | Original title | String |
| `title_clean` | Cleaned title | String |
| `founding_year` | Founding year | Numeric |
| `frequency_raw` | Original publication frequency | String |
| `frequency_days` | Number of days between two issues | Numeric |
| `price_subscription1` | Annual subscription price, within the département (francs) | Numeric |
| `price_subscription2` | Annual subscription price, outside the département (francs) | Numeric |
| `price_issue` | Price of a single issue (francs) | Numeric |
| `price_ad` | Advertising price, *annonces* (francs per line) | Numeric |
| `price_notice` | Advertising price, *réclames* (francs per line) | Numeric |
| `circulation` | Print run (number of copies) | Numeric |
| `editor` | Editor-in-chief (*rédacteur*) | String |
| `director` | Director | String |
| `manager` | Manager (*gérant*) | String |
| `printer` | Printer | String |
| `ad_agency` | Advertising agency | String |
| `description` | Additional description | String |

#### Categories

| Variable | Description | Values |
|---|---|---|
| `geo_scope1` | Area of diffusion (simple), regex-based on title only | String |
| `geo_scope2` | Area of diffusion (elaborate), regex-based on title only | String |
| `pol_orientation_raw` | Political orientation in the directory | String |
| `specialty_raw` | Specialty as reported in the directory | String |
| `pol_categories` | Political orientation(s), regex-based | String |
| `spe_categories` | Specialty(ies), regex-based | String |

### Crosswalk

The crosswalk between the *PLA* and *FND* datasets allows researchers to easily add information from one dataset to the observations of the other, without double-counting newspapers. Hence, it only includes matched observations.

#### Identifiers

| Variable | Description | Values |
|---|---|---|
| `FND_newspaper_year_id` | Observation identifier - key to the FND | String |
| `PLA_newspaper_mun_year_id` | Observation identifier - key to the PLA | String |

#### Match quality

| Variable | Description | Values |
|---|---|---|
| `match_tier` | Confidence tier of the match (A to D) | String |
| `match_dist_title` | Distance between the two titles | Numeric |
| `match_same_com` | Dummy for same municipality | Numeric |

### PLA municipality weights

This additional dataset lists all *PLA* observations, identified by their unique identifier (`PLA_newspaper_mun_year_id`), and can therefore be merged with the *PLA* on this identifier. Each observation is classified according to the crosswalk (`pla_mun_status`): (1) the observation is matched to the *FND*; (2) the observation is not matched, but another municipality of the same record and département is matched in that year; and (0) all other cases. The dataset also contains an alternative set of municipality weight (`weight_mun_crosswalk`), which is set to zero for observations of case (2), their weight being reallocated to the matched municipality.

#### Identifier

| Variable | Description | Values |
|---|---|---|
| `PLA_newspaper_mun_year_id` | Observation identifier - key to the PLA | String |

#### Weights

| Variable | Description | Values |
|---|---|---|
| `pla_mun_status` | Municipality matching status | Numeric |
| `weight_mun_crosswalk` | Municipality new weight | Numeric |

### INSEE municipality table (2014)

Both datasets report the 2014 INSEE municipality code (`com_2014`) of each observation. We additionally provide a table of all 2014 municipalities, which can be merged on this code to retrieve the corresponding higher administrative levels (*canton*, *arrondissement*, *département*, and *région*). Large cities spanning several cantons, such as Lyon or Marseille, have no single canton code and are flagged by `d_canton_multi_2014`.

#### Identifier

| Variable | Description | Values |
|---|---|---|
| `com_2014` | INSEE municipality code | String |
| `libelle_2014` | INSEE municipality name | String |

#### Administrative levels

| Variable | Description | Values |
|---|---|---|
| `d_canton_multi_2014` | =1 if the municipality spans several cantons | Numeric |
| `canton_code_2014` | INSEE canton code | String |
| `arrondissement_code_2014` | INSEE arrondissement code | String |
| `department_code_2014` | INSEE département code | String |
| `region_code_2014` | INSEE region code | String |
| `region_name_2014` | INSEE region name | String |

## Variables Construction

### Geographical Market

The simpler version (`geo_scope1`) is based only on explicit references to an administrative level (“*canton*”, “*arrondissement*”, “*département*” or “*région*”, and their derivatives), while the more elaborate version (`geo_scope2`) adds a list of adjectives and place names to these administrative references, as well as a national level.

### Political Orientation

The `pol_categories` variable captures the political or ideological alignment of each newspaper.

Newspapers are classified into nine non-mutually exclusive categories, so that a single publication may belong to several groups. The two additional categories, non-political and neutral, are exclusive.

- Republican
- Centrist
- Socialist
- Conservative
- Monarchist
- Bonapartist
- Legitimist
- Orleanist
- Nationalist
- Non-political
- Neutral
