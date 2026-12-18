# Local Newspapers in Third Republic France: Two Harmonized Datasets, 1871–1914

Maxence Castiello, Maxime Chabriel

The Online Appendix of the paper can be found [here](https://maximechabriel.github.io/local-press-french-third-republic/online_appendix.html).

Despite the central role of local newspapers in French society and politics during the Third Republic, systematic data on the press of this period have been lacking. We construct two complementary panel datasets of French local newspapers for 1871–1914, together with a crosswalk linking them, drawing on (i) an online inventory of publications and (ii) annual press directories. The datasets cover about 19,000 titles geolocated at the municipality level, recording detailed information such as founding date, frequency, political leaning, circulation, prices and key personnel. These datasets open new avenues for research into the geography, institutional structure, and political economy of the French press at a fine geographic scale. We present some insights into the potential applications underlying these datasets, documenting the temporal dynamics and spatial disparities of the newspaper market and studying the relationship between local newspaper supply and electoral results.

**Keywords**: Newspapers, Media, Third Republic, France, Press directories, Historical data.

**JEL Classification**: N01, N43, N83, N93, D72, L82, C81.

## Overview

This article presents the building methodology and content of two complementary panel datasets on historical French local newspapers during the Third Republic. The first is constructed from *Presse locale ancienne*, the searchable online inventory of local newspapers of the *Bibliothèque nationale de France* (hereafter, the *PLA* dataset), and spans the entire period. The second (hereafter, the *FND* dataset) is derived from the *Annuaire de la presse*, a series of contemporaneous annual press directories that contain detailed time-varying information annually, with a few gaps. In addition, we provide a fuzzy-matched crosswalk table linking the two datasets, which allows information to be combined across them. Together, our datasets provide newspaper-level information including title, founding year, place and frequency of publication, geographical market, circulation, prices, advertising agencies, key personnel, political leaning, topical specialization and language of publication, although information is not complete for every entry. We cover the 1871–1914 period, which corresponds to the political transition of France from an authoritarian empire to a liberal parliamentary regime.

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

## The *Presse Locale Ancienne* (*PLA*) dataset

The *PLA* dataset is based on the *Presse locale ancienne* online platform developed by the National Library of France (*Bibliothèque nationale de France, BnF*).

The dataset offers the most comprehensive snapshot of active newspapers across 80 *départements* in Metropolitan France between 1871 and 1914. It consists of panel data for a collection of 18,878 recorded newspapers over a period of up to 44 years.

This source is the product of extensive work by successive generations of historians and archivists who systematically examined archival and historical materials on a *département*-by-*département* basis to compile a highly comprehensive collection of newspaper titles. By construction, this implies that titles for which no archival trace exists are absent from the catalog, even if such newspapers may have existed.

## The French Newspapers Directory (*FND*) dataset

The *FND* dataset draws on a series of annual press directories published from 1880 onward.

The dataset is derived from a series of 32 historical directories and consists of a panel of 16,828 unique newspapers, for a total of 104,080 observations at the newspaper × year level. Because each *Annuaire de la presse* was published in January and compiled from information collected during the previous year, we assign each edition to the preceding year. The panel therefore covers 1879 to 1913, with three missing years (1901, 1903 and 1905).

While the directories intended to be comprehensive, they may have omitted newspapers that were not actively publishing, did not accept advertisements, or did not respond to the publisher’s inquiries. Consequently, entries recorded in the directories only represent a share of the actual number of existing titles at the time, and may be biased towards the most commercial ones.

## Crosswalk between the two datasets

The crosswalk only includes matched observations, and each observation of either dataset is matched at most once. Each row of the crosswalk links a unique observation of the *FND*, identified by a newspaper and a year and located in a given municipality, to the corresponding unique observation of the *PLA*, defined by a record (ISSN), a municipality and a year.

Overall, 56,168 newspaper-year observations of the *FND* are matched to the *PLA*, that is 59.4% of the observations located in the *départements* covered by the *PLA*. Symmetrically, 53.1% of the *PLA* observations over the years covered by the directories are matched to the *FND*. Most matches are highly reliable: 86.5% of them are of tier A and 11.3% of tier B. In total, 8,426 *FND* newspapers are linked to 8,344 *PLA* records.

Matches are classified and retained as follows:

- A. identical titles in the same municipality;
- B. nearly identical titles (a distance of at most 0.05) in the same municipality;
- C. similar titles (a distance of at most 0.10) in the same municipality;
- D. identical titles in another municipality of the same département, which typically corresponds to a newspaper printed in a nearby town.

Given the share of unmatched observations, we advise against pooling both datasets, as this would double-count newspapers that appear in both sources but could not be matched. Instead, we recommend using one of the two datasets as the reference sample, and relying on the crosswalk to supplement the matched observations with information from the other source.

## Applications

To illustrate the analytical value of our datasets, we present several practical applications that investigate the dynamics, geography and political dimensions of the French press during the Third Republic. We first document the rapid expansion and diversification of the newspaper market between 1871 and 1914, paralleling the liberalization of the press and major political events. We then analyze the spatial distribution of newspapers at multiple administrative levels, revealing substantial and persistent regional disparities linked to demographic and economic characteristics. Finally, we investigate the relationship between newspapers and politics, showing that the press was highly politicized and that changes in local newspaper composition are closely associated with shifts in political affiliation.

**Political Orientation of Newspapers over Time**

![Political Orientation of Newspapers over Time](2_analysis/production/figures/political_composition_share.png)

The figure reports for each year the distribution of political orientations among newspapers with a political orientation, in the *PLA* (top panel) and *FND* (bottom panel) datasets. Newspapers with several orientations in a given year are split equally across them.
