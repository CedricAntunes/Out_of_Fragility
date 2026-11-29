# Out of Fragility

Replication repository for *Out of Fragility*, by Cedric Antunes, Maral Kichian
and Christoph Zürcher: a study of sustained exits from state fragility,
1971 to 2022.

## Abstract

While we have a good understanding of how states become fragile, we know much
less about how states exit fragility. We introduce a new measure of fragility
exit and identify 35 episodes of exit from fragility since the end of
post-decolonization era in 1971. Next we conduct qualitative case studies on
all 35 exits to identify mechanisms and pathways. We corroborate findings with
a hazard model. Fragility exits are political: they involve a reconfiguration
of the political order. Democratization is a common vehicle, but roughly about
one in three exits occurred under continued authoritarian rule. Civil society
and popular mobilization mattered across both pathways. War or its end was
linked to exit in one third of cases. Economic factors cut against
conventional wisdom: the cases show no role for ODA or GDP growth, and where
economic conditions mattered, they operated by destabilizing incumbent
regimes. External actors had considerably less influence than is often
assumed.

**Keywords:** state fragility; fragility exit; democracy; political violence;
rule of law; institutional change; political settlements; mixed methods

*Working version, 25 November 2026. Please do not cite or circulate.*

## What is in this repository

1. the code that builds the country-year analysis panel from its original sources;
2. the panel itself, so the analyses can be run without rebuilding it;
3. the discrete-time hazard models behind the main results (Table 4); and
4. the scripts behind every appendix table and figure.

## Contents

- [Abstract](#abstract)
- [Quick start](#quick-start)
- [Repository layout](#repository-layout)
- [Requirements](#requirements)
- [The analysis panel](#the-analysis-panel)
- [The fragility index and sustained exit](#the-fragility-index-and-sustained-exit)
- [Building the panel](#building-the-panel)
- [Main hazard models](#main-hazard-models)
- [Appendix scripts](#appendix-scripts)
- [Where each result comes from](#where-each-result-comes-from)
- [Data sources](#data-sources)
- [Conventions](#conventions)
- [Changes from the legacy build](#changes-from-the-legacy-build)
- [Known limitations](#known-limitations)
- [Authors and contact](#authors-and-contact)

## Quick start

To reproduce the results from the committed panel, with no rebuild needed:

```r
# From the repository root (the folder that contains this README).
standardized_data_final <- readRDS(here::here("Analysis-Data", "standardized_data_final.rds"))

source(here::here("Analysis", "v-dem_hazard_model.R"))   # Table 4
```

Then run the appendix scripts in order:

```sh
Rscript Appendix/01_hazard_tables.R
Rscript Appendix/02_fragility_state_capacity_correlation.R
# ...and so on through the last numbered script
```

`01_hazard_tables.R` re-estimates Table 4 first and stops if any democracy
estimate or event count differs from the paper. Every table after that check
is therefore produced by a pipeline that has been verified against Table 4.

## Repository layout

```
README.md
Analysis-Data/                  the analysis panel and its documentation
  standardized_data_final.rds   the panel (8,410 country-years, 175 countries, 97 variables)
  standardized_data_final.csv   the same panel as CSV
  codebook.csv                  every variable: coding, source, building script
  exit_universe.csv             first sustained exit (K = 5) per country, by index variant
  coverage.csv                  non-missing share and year range of each variable
  checks.csv                    validation checks run on the panel, with status
Dataset-Construction/           builds the panel from the raw sources
  00_config.R                   paths, analysis window, thresholds, shared helpers
  01_universe.R ... 17_*.R      one script per source (see "Building the panel")
  join_build_panel.R            joins all sources; writes the panel and its documentation
Analysis/                       main hazard models
  v-dem_hazard_model.R          Table 4 (V-Dem index, primary)
  vdem_norl_hazard_model.R      V-Dem index without rule of law
  wgi_hazard_model.R            WGI index
Appendix/                       appendix tables and figures, numbered in run order
  00_common_parameters_tables.R shared paths, variables and helpers (sourced, not run)
  01_hazard_tables.R ... 08_*.R see "Appendix scripts"
Dataset/, Data-Construction/,   legacy (pre-November 2026) build scripts and panel,
Legacy-Dataset/                 kept for reference only; not used by any current script
```

## Requirements

R 4.3 or later. Packages:

| Purpose | Packages |
|---|---|
| Building the panel | `dplyr`, `tidyr`, `readr`, `readxl`, `haven`, `here`, `countrycode`, `WDI` |
| Hazard models | `dplyr`, `tidyr`, `tibble`, `stringr`, `purrr`, `brglm2`, `sandwich`, `splines`, `knitr`, `kableExtra`, `fixest` |
| Appendix | the above plus `ggplot2` and `rlang` |

```r
install.packages(c("dplyr", "tidyr", "tibble", "stringr", "purrr", "rlang",
                   "readr", "readxl", "haven", "here", "countrycode", "WDI",
                   "brglm2", "sandwich", "knitr", "kableExtra", "fixest", "ggplot2"))
```

Every path in the repository is built with `here::here()`, so the scripts run
from any working directory inside the repository. Nothing points to a
location on the authors' computers.

## The analysis panel

`Analysis-Data/standardized_data_final.rds` is an unbalanced country-year
panel:

| | |
|---|---|
| Country-years | 8,410 |
| Countries | 175 |
| Years | 1971 to 2022 |
| Variables | 97 |

The panel keeps every variable in its original units. It contains no
standardized or lagged copies; the analysis scripts create those. Variable
groups, as labeled in `codebook.csv`:

| Group | Variables | Examples |
|---|---|---|
| Keys | 3 | `ISO_CODE_3`, `COUNTRY_NAME`, `YEAR` |
| Fragility indices | 21 | `VDEM_INDEX`, `VDEM_STATUS`, the four V-Dem components, WGI index |
| Regimes | 32 | `BOIX_DEMOCRACY`, `REGIME_DURABILITY_YEARS`, `PARTIAL_DEMOCRACY_WITH_FACTIONALISM`, GWF, Polity, FH, DD, ERT |
| Conflict | 17 | `WAR_RECENT5`, `UCDP_SUBSTANTIVE_COUNTRY_CESSATION_RECENT3`, `WAR_CHRONIC` |
| Mobilization | 6 | `NAVCO_N_INCUMBENT_ONSET` |
| External | 4 | `N_TOTAL_TROOPS`, `UN_PKO_ONSET_RECENT3` |
| Economy | 7 | `LOG_GDP_PER_CAPITA`, `GDP_DEFLATOR`, `LOG_ODA_PER_CAPITA` |
| Leaders | 4 | `REIGN_LEADER_CHANGE` |
| Other | 3 | `STATE_CAPACITY`, `NEW_CONSTITUTION` |

`codebook.csv` documents every variable. Coverage differs by source (see
`coverage.csv`). The ones that matter most for the hazard models are Polity
(to 2018), NAVCO (to 2019), Boix-Miller-Rosato (to 2020), GWF (to 2010), DD
(to 2008), Hanson-Sigman state capacity (to 2015) and WGI (1996 onward, with
no 1997, 1999 or 2001 release).

## The fragility index and sustained exit

### Index

The fragility index is the first principal component of four V-Dem v16
indicators. It is oriented so that **higher values mean less fragility**:

| Component | V-Dem variable | Direction in the index |
|---|---|---|
| Regime corruption | `v2xnp_regcorr` | reversed |
| Political violence by non-state actors | `v2caviol` | reversed |
| Rule of law | `v2x_rule` | as is |
| Rigorous and impartial public administration | `v2clrspct` | as is |

The components are standardized over the pooled 1971 to 2022 panel before the
PCA. The first component explains 77.8% of the variance, with loadings 0.524
(corruption), 0.394 (violence), 0.542 (rule of law) and 0.526
(administration).

### Status

Each country-year is classified against that year's cross-country
distribution, using `quantile(type = 7)`:

| Status | Rule |
|---|---|
| Fragile | at or below the 30th percentile |
| Transitioning | above the 30th, at or below the 35th percentile |
| Non Fragile | above the 35th percentile |

### Sustained exit

A country makes a sustained exit at horizon K in year t when all three of
the following hold:

1. it has completed at least five consecutive Fragile years at some point
   before t (not necessarily just before t);
2. year t−1 is Fragile or Transitioning; and
3. years t to t+K−1 are all Non Fragile, and all are observed.

Only a country's first sustained exit counts. Because K years must be
observed, exits can be identified through 2023−K. The paper reports K = 3,
5 and 7; K = 5 is the reference horizon.

### Index variants

The panel carries several versions of the index so that results can be
compared. Each one has a matching `*_STATUS` variable.

| Variable | Scaling | Components | First exits, K = 5 |
|---|---|---|---|
| `VDEM_INDEX` (primary) | pooled | all four | 35 |
| `VDEM_INDEX_NORL` | pooled | without rule of law | 40 |
| `VDEM_INDEX_WY` | within-year | all four | 35 |
| `VDEM_INDEX_NORL_WY` | within-year | without rule of law | 39 |
| `VDEM_INDEX_LEGACY_V14` | published index (V-Dem v14) | all four | 36 |
| `VDEM_INDEX_NORL_LEGACY_V14` | published index (V-Dem v14) | without rule of law | 39 |
| `WGI_INDEX` | WGI (Appendix B) | all four | 9 |

Pooled scaling is primary because scores stay comparable across years: a
country whose institutions do not change keeps the same score even when other
countries change. Within-year scaling gives every year mean zero, so a score
measures a country's position relative to that year. Because status is
defined by annual percentiles, the two scalings classify almost every
country-year the same way.

The original PCA was run in Excel and its code was not kept.
`02_vdem_index.R` reconstructs it. On V-Dem v14 with within-year scaling it
reproduces the published scores (correlation 0.99995) and the published exit
universe exactly (36 exits; 39 without rule of law). The legacy variables are
kept only so that this check can be repeated.

### Exit universe (primary index, K = 5)

| | | | |
|---|---|---|---|
| Angola 2018 | Dominican Republic 1997 | Kenya 2009 | Paraguay 2008 |
| Argentina 1983 | Ecuador 1979 | Kyrgyz Republic 2011 | Peru 2001 |
| Armenia 2018 | El Salvador 2006 | Mauritania 1992 | Philippines 1987 |
| Bolivia 1985 | Ethiopia 1991 | Mexico 1994 | Serbia 2001 |
| Bosnia and Herzegovina 2000 | Gabon 1990 | Morocco 1993 | Sierra Leone 2018 |
| Brazil 1988 | Georgia 2004 | Myanmar 2015 | Sri Lanka 2015 |
| China 1977 | Ghana 2000 | Nepal 2007 | Thailand 1994 |
| Colombia 1997 | Indonesia 2003 | Nicaragua 1990 | Tunisia 2011 |
| | Iran 1990 | Panama 1990 | Uganda 1986 |

Compared with the published V-Dem v14 universe of 36 exits, 29 exits are
unchanged:

- **No longer qualify:** Gambia (2017) and Madagascar (1993).
- **Newly qualifies:** Morocco (1993).
- **Exit year moved:** Colombia 1992 to 1997, El Salvador 2009 to 2006,
  Serbia 2000 to 2001, Sierra Leone 2007 to 2018, Thailand 1995 to 1994.

`Analysis-Data/exit_universe.csv` lists the exits under every index variant.

## Building the panel

The build reads the raw sources from `data-raw/`, which is not distributed
with the repository (see [Data sources](#data-sources)). With those files in
place, run the scripts in `Dataset-Construction/` in numeric order and then
`join_build_panel.R`. Each step saves one intermediate file to
`data/intermediate/`. The join writes the panel and its documentation to
`data/final/`; the copy committed in `Analysis-Data/` is that output.

| Script | Builds |
|---|---|
| `00_config.R` | paths, the 1971 to 2022 window, percentile thresholds, shared helpers (sourced by every step) |
| `01_universe.R` | the country-year universe |
| `02_vdem_index.R` | V-Dem fragility index (PCA), all variants, annual status |
| `03_wgi_index.R` | WGI index and status (Appendix B) |
| `04_polity.R` | Polity5 scores and regime durability |
| `05_regime_transitions.R` | Boix-Miller-Rosato democracy and transitions, ERT episodes, V-Dem regime type |
| `06_gwf_regimes.R` | Geddes-Wright-Frantz regimes |
| `07_fh_dd_regimes.R` | Freedom House and Democracy-Dictatorship |
| `08_reign_leadership_change.R` | REIGN leader changes |
| `09_ucdp_war.R` | UCDP war indicators |
| `10_ucdp_chronic.R` | acute and chronic conflict, post-conflict years |
| `11_ucdp_termination.R` | UCDP conflict termination |
| `12_ucdp_troops.R` | foreign states supporting either side in internal conflicts |
| `13_navco_mass_mobilization.R` | NAVCO mass campaigns |
| `14_un_pko.R` | UN peacekeeping operations |
| `15_ccp.R` | new constitutions (Comparative Constitutions Project) |
| `16_wdi_macroeconomics.R` | GDP per capita, growth, GDP deflator, ODA |
| `17_state_capacity.R` | Hanson-Sigman state capacity |
| `join_build_panel.R` | joins every step; writes the panel, codebook, coverage, exit universe and checks |

`checks.csv` records the validation checks run on the panel: unique keys,
columns matching the codebook, binary variables coded 0/1, status labels,
reproduction of the published 36 and 39 exits from the legacy index, and
presence of GDP per capita. All pass for the committed panel.

## Main hazard models

The three scripts in `Analysis/` share one specification and differ only in
the fragility index (`INDEX_VAR` near the top of each script).

| Script | Index | First exits (K = 3 / 5 / 7) | Modeled events (K = 3 / 5 / 7) |
|---|---|---|---|
| `v-dem_hazard_model.R` | `VDEM_INDEX` | 40 / 35 / 29 | 36 / 35 / 29 |
| `vdem_norl_hazard_model.R` | `VDEM_INDEX_NORL` | 45 / 40 / 30 | 42 / 39 / 29 |
| `wgi_hazard_model.R` | `WGI_INDEX` | 13 / 9 / 8 | 12 / 9 / 8 |

Each script checks its exit universe against the expected counts, and the
V-Dem script also checks the exact 35 country-years, before estimating
anything. The scripts read `standardized_data_final` from the R session and
write their LaTeX tables and audit files to the working directory.

### Specification

- **Risk set:** Fragile or Transitioning country-years after the country has
  completed its five-year Fragile spell and before its first sustained exit,
  plus the exit year.
- **Outcome:** first sustained exit at K = 3, 5 or 7.
- **Estimator:** discrete-time logit with bias reduction (`brglm2`,
  `type = "AS_mixed"`), started at zero with `maxit = 2000`,
  `epsilon = 1e-7` and `slowit = 0.5`.
- **Duration dependence:** natural spline in time at risk,
  `splines::ns(t_at_risk, df)` with `df = max(1, min(3, unique values − 1))`.
- **Standard errors:** clustered by country (`sandwich::vcovCL`, cluster
  `ISO_CODE_3`).
- **Predictors:** lagged one year on the completed country-year panel.
  Continuous predictors are standardized over the full panel; binary
  predictors stay 0/1. Estimates are reported as odds ratios with 95%
  confidence intervals.

### Covariates (Table 4)

| Variable | Meaning |
|---|---|
| `BOIX_DEMOCRACY` | democracy, Boix-Miller-Rosato (binary) |
| `PARTIAL_DEMOCRACY_WITH_FACTIONALISM` | Polity partial democracy with factionalism (binary) |
| `REGIME_DURABILITY_YEARS` | years since the last regime change (Polity) |
| `LOG_GDP_PER_CAPITA` | log GDP per capita, constant 2015 US$ (WDI `NY.GDP.PCAP.KD`) |
| `GDP_DEFLATOR` | inflation, GDP deflator, annual % (WDI) |
| `NAVCO_N_INCUMBENT_ONSET` | onsets of mass campaigns targeting the incumbent |
| `WAR_RECENT5` | war in the preceding five years |
| `UCDP_SUBSTANTIVE_COUNTRY_CESSATION_RECENT3` | intrastate conflict (25+ battle deaths) terminated in the past three years, UCDP outcomes 1 to 4 |
| `N_TOTAL_TROOPS` | number of foreign states sending troops to either side of an internal conflict (a count of states, not soldiers) |
| `UN_PKO_ONSET_RECENT3` | onset of a UN peacekeeping operation in the past three years |

The no-rule-of-law model uses the same ten covariates, so that the democracy
estimate can be compared across the two indices.

Because of source coverage (Polity to 2018, NAVCO to 2019, BMR to 2020), the
last at-risk year with complete covariates is 2019 for K = 3, 2018 for K = 5
and 2016 for K = 7.

## Appendix scripts

The scripts in `Appendix/` are numbered in the order they should be run. All
of them source `00_common_parameters_tables.R`, which sets the input path
(`Analysis-Data/standardized_data_final.rds`), the output folder
(`Appendix/outputs/`), the Table 4 covariates and the shared helpers. That
includes the status rules, the hazard risk-set builder, the stabilized
`brglm2` fit and the LaTeX table writer.

| Script | Produces | Notes |
|---|---|---|
| `01_hazard_tables.R` | Table 4 check; Tables A20 to A22 | A20: annual 25th/40th-percentile thresholds. A21: fixed pooled 30th/35th-percentile thresholds. A22: fixed 1971 to 1985 base-period thresholds. Stops if Table 4 is not reproduced exactly. |
| `02_fragility_state_capacity_correlation.R` | Figure 4 | Correlation of each index with Hanson-Sigman state capacity: pooled, year-adjusted, and country-and-year-adjusted. Intervals from a bootstrap of whole country histories (2,000 draws). V-Dem 1971 to 2015 (6,686 country-years); WGI 1996 to 2015 (2,700). |
| `03_democracy_alternative_measures.R` | Figure 7 and its tables | Six democracy measures (BMR, GWF, DD, Freedom House, Polity, V-Dem electoral democracy) under three specifications, for the V-Dem and WGI indices with and without rule of law, at K = 5. Checks the exit universes and that the main-specification BMR estimate reproduces Table 4. |
| `04_fig_offdiagonal_fragility_regime.R` | Figure 5 | Democratic yet fragile, and autocratic yet non-fragile, country-years (1971 to 2020; BMR ends in 2020). |
| `06_vdem_wgi_ols_bootstrap.R` | Figure 3 | WGI index against the V-Dem index, 1996 to 2022 (4,060 country-years, 171 countries), with the OLS line, plus pooled and within-country correlations with bootstrap intervals. |
| `07_fragility_state_capacity_distribution.R` | Table A3 | Country-years by state-capacity category (within-year 70th/30th percentiles) and fragility status. |
| `08_pca_component_diagnostics.R` | Tables A4 to A6; Figure 6 | Component correlations, PCA loadings and variance explained, and the distribution of cross-dimensional ranges. The WGI columns need the WGI component file (see [Known limitations](#known-limitations)). |

Bootstrap scripts use the seed `20260909`.

## Where each result comes from

| Paper item | Script |
|---|---|
| Table 4 | `Analysis/v-dem_hazard_model.R` (checked again by `Appendix/01_hazard_tables.R`) |
| Hazard models without rule of law | `Analysis/vdem_norl_hazard_model.R` |
| Hazard models on the WGI index | `Analysis/wgi_hazard_model.R` |
| Figure 3 | `Appendix/06_vdem_wgi_ols_bootstrap.R` |
| Figure 4 | `Appendix/02_fragility_state_capacity_correlation.R` |
| Figure 5 | `Appendix/04_fig_offdiagonal_fragility_regime.R` |
| Figure 6 | `Appendix/08_pca_component_diagnostics.R` |
| Figure 7 | `Appendix/03_democracy_alternative_measures.R` |
| Table A3 | `Appendix/07_fragility_state_capacity_distribution.R` |
| Tables A4 to A6 | `Appendix/08_pca_component_diagnostics.R` |
| Tables A20 to A22 | `Appendix/01_hazard_tables.R` |
| Exit universe (K = 5) | `Analysis-Data/exit_universe.csv`, built by `Dataset-Construction/join_build_panel.R` |
| PCA loadings, variance explained | `Dataset-Construction/02_vdem_index.R` |

## Data sources

The raw files are not stored in this repository. To rebuild the panel, place
them under `data-raw/` with the paths below. The build reads them only
through `raw_path()` in `00_config.R`. MD5 checksums identify the exact files
used; check a copy with `tools::md5sum()` in R.

| Path in `data-raw/` | Source and version | Used by | MD5 |
|---|---|---|---|
| `vdem/vdem_v16.RData` | V-Dem v16 (March 2026), `vdemdata` package at commit `f4dd26922e658442524dfd954bf14f7ebe622d5d`; primary | `02`, `05` | `cbba9b613f5fc0478255932bbf67fcca` |
| `vdem/vdem_v14.RData` | V-Dem v14 (March 2024), `vdemdata` at commit `93f2c195505274842dfabd966447ef8c41340328`; legacy index check only | `02` | `0f93300992e807d42fbb42373992e715` |
| `bmr/democracy-v4.0.csv` | Boix, Miller and Rosato, *A Complete Data Set of Political Regimes*, v4.0 (1800 to 2020) | `05` | `40dcce1cf6214c34d14cdae9014b3a8a` |
| `ert/ert_v16_episodes.rda` | Episodes of Regime Transformation v16 (Maerz et al.), `vdeminstitute/ERT` at commit `7fd51ce856a054582820bb0ac0ccae85371ff9be` | `05` | `a53962e755b1699fedbda4a2bd8e121a` |
| `polity/p5v2018.xls` | Polity5 annual time series, 1946 to 2018 | `04` | `5c18d7e7dd7ed7e0ecb6f2fdcc6f8e61` |
| `gwf/GWF_AllPoliticalRegimes.dta` | Geddes, Wright and Frantz, Autocratic Regimes 1.2, country-year file (1946 to 2010) | `06` | `7b1e2df17e371a2eaf1870d931ed92e5` |
| `fh_dd/fh_dd_final.RDS` | Freedom House, *Freedom in the World* 1973 to 2025, and Cheibub, Gandhi and Vreeland, *Democracy and Dictatorship Revisited* v1, combined | `07` | `19e61c74fddab10996f3e578f8d25bba` |
| `reign/leader_list_8_21.csv` | REIGN leader list, August 2021 | `08` | `0d985656d829ff96c6a8665767c20268` |
| `ucdp/ucdp-prio-acd-231-xlsx.zip` | UCDP/PRIO Armed Conflict Dataset v23.1 | `09`, `10`, `12` | `53a69abaad0e24d0e16e2c857a25af81` |
| `ucdp/UCDPConflictTerminationDataset_v4_2024_Conflict.csv` | UCDP Conflict Termination Dataset v4-2024, conflict level | `11` | `c120e1d2ce9108f4584e39edda0ad53a` |
| `navco/navco_1_3_dataverse_files.zip` | NAVCO 1.3 (Chenoweth and Shay), Harvard Dataverse | `13` | `b2fe0fd014e040f021c746278bec0af4` |
| `un_pko/DPPADPOSS-PKO.csv` | UN DPPA/DPO peacekeeping operations list | `14` | `561649ea085989be7b281b493ac9380e` |
| `ccp/ccpcce_v6.zip` | Comparative Constitutions Project, Chronology of Constitutional Events v6 | `15` | `87e6f27d1b394e15de13221edc42e82b` |
| `wdi/wdi_2026-11-04.csv` | World Development Indicators, downloaded November 4, 2026 | `16` | `e5c90da8ace6031730efd467d17e2d52` |
| `state_capacity/StateCapacityDataset_v1.dta.zip` | Hanson and Sigman, *Leviathan's Latent Dimensions*, state capacity v1 | `17` | `77835a78772cc18bfdca88779273a277` |
| `wgi/wgi - PCA data.xlsx`, `wgi/PCA-WGI without RoL.xlsx` | WGI fragility index, Excel PCA output (Appendix B) | `03` | `39f5d75f15afc370eff7e5d1716a0c21`, `0faf0e8d2bbe575769fa38b0770a4128` |
| `legacy_index/*` | published V-Dem v14 index and thresholds (Excel PCA output), and the 8,304 published panel keys | `02` | |
| `country_names.csv` | country names used in the panel (World Bank style), by ISO code | `01` | `fc5d4886e4612a0916a7d147b01c54e2` |

"Used by" gives the script number in `Dataset-Construction/`.

The WDI is the only source read from a live API. The download is dated and
the build uses that dated file, so every rebuild uses the same vintage. A new
download will differ. In particular, the November 2026 vintage includes
Venezuela's 2015 to 2022 GDP deflator (225,652% in 2018), which earlier
vintages did not report.

## Conventions

- **Country codes.** ISO 3166 alpha-3, following V-Dem (`country_text_id`).
  Kosovo is `XKX`. Predecessor states take the code V-Dem uses for the same
  territory: Yugoslavia and the Federal Republic of Yugoslavia are `SRB`,
  Czechoslovakia is `CZE`, North Yemen is `YEM`. Where a source has both units
  in a transition year, the successor is kept.
- **Universe.** V-Dem country-years from 1971 to 2022 with all four index
  components observed, from the year of independence (`SOVEREIGN_FROM` in
  `01_universe.R`). Palestine, Somaliland, Hong Kong and Zanzibar are
  excluded as non-sovereign. Taiwan and the German Democratic Republic are
  included (`INCLUDE_TWN_DDR <- TRUE`).
- **Rolling windows.** `*_RECENT3` and `*_RECENT5` mean any event in years
  t−2 to t and t−4 to t. The hazard models lag every predictor by one year, so
  in a model year t these windows cover t−3 to t−1 and t−5 to t−1.
- **Missing values.** Years outside a source's coverage stay `NA` and are
  never filled with zeros. The exception is UCDP-based variables, which are
  zero in country-years with no recorded conflict.
- **Orientation.** The indices are stored with higher values meaning less
  fragile. Appendix diagnostics that report "higher = more fragile" negate
  them explicitly.

## Changes from the legacy build

The previous panel (`Legacy-Dataset/legacy_standardized_data_final.RDS`) was
built by the scripts in `Dataset/`, from intermediate files whose code was
partly lost. The current build reproduces every legacy variable except where
the legacy coding was wrong. The intended differences are:

- **Fragility index.** Rebuilt in R on V-Dem v16 with pooled scaling
  (previously Excel, V-Dem v14, within-year scaling). The legacy fragility
  dummies were mislabeled in 389 country-years.
- **Polity.** The legacy script treated Polity's `scode` as an ISO code, and
  kept the special codes −66, −77 and −88 as values (315 country-years).
  Special codes are now missing.
- **REIGN.** Serbia was missing entirely; it is now mapped.
- **Foreign troops.** `N_TOTAL_TROOPS` was taken from one arbitrary conflict
  per country-year (Mali 2014: 0 instead of 33). It now counts the distinct
  foreign governments supporting either side in any internal conflict
  located in the country.
- **GWF.** Built from the official country-year file instead of a hand-built
  spell list. This adds Iran after 1979, codes the party-military-personal
  hybrid in every subtype it contains (132 country-years), and leaves years
  GWF does not code missing instead of 0.
- **NAVCO.** East German campaigns had been credited to Germany.
- **New constitutions.** Built directly on the universe instead of on the
  panel it was merged into.
- **Kosovo.** War years had been missing.
- **Serbia.** The legacy session-level patch (`Data-Construction/Serbia_fix.R`)
  is replaced by the predecessor mapping above, applied in each source.
- **BMR.** Read from the original Boix-Miller-Rosato file instead of the copy
  in V-Dem, which left Serbia 1992 to 2005 missing.
- **Universe.** Bahrain 1971 to 2001, Papua New Guinea 1975, 2021 and 2022,
  Taiwan and the German Democratic Republic are now included (8,410
  country-years, against 8,304 in the published panel).

Legacy variable names map to current ones as follows:

| Legacy name | Current name |
|---|---|
| `NEW_VDEM_LOADING_FACTOR_1_NORMALIZED.y` | `VDEM_INDEX` (or `VDEM_INDEX_LEGACY_V14` for the published index) |
| `NEW_VDEM_NORL_LOADING_FACTOR_1_NORMALIZED` | `VDEM_INDEX_NORL` |
| `WGI_LOADING_FACTOR_1_NORMALIZED` | `WGI_INDEX` |
| `WGI_NORL_LOADING_FACTOR_1_NORMALIZED` | `WGI_INDEX_NORL` |
| `VDEM_FRAGILE_IDEAL`, `VDEM_NORL_FRAGILE_IDEAL` | `VDEM_STATUS == "Fragile"`, `VDEM_STATUS_NORL == "Fragile"` |
| `INSTITUTIONAL_DEMOCRACY_SCORE` | `POLITY_DEMOCRACY_SCORE` |
| `INSTITUTIONAL_AUTOCRACY_SCORE` | `POLITY_AUTOCRACY_SCORE` |
| `LOG_ODA_RECEIVED_PER_CAPITA` | `LOG_ODA_PER_CAPITA` |

All ten Table 4 covariates keep their legacy names.

## Known limitations

- **WGI components.** The WGI index is read from Excel PCA output, as in the
  published version. The four WGI component series behind it are not in the
  repository. Until they are added as `Analysis-Data/wgi_components.csv`
  (columns `ISO_CODE_3`, `YEAR`, `CC`, `PV`, `RL`, `GE`), the WGI entries in
  Tables A4 to A6 and Figure 6 cannot be recomputed. Downloading the WGI
  again would not reproduce them: the World Bank revised the WGI methodology
  in December 2025, and the index was built from the earlier release
  (1996 to 2023).
- **Freedom House and Democracy-Dictatorship.** These are read from a file
  that combines the two original releases. The script that built it is kept
  in `Dataset/FH_cleaning.R`; the original release files are not.
- **Analysis window.** The panel ends in 2022. Exits are identifiable through
  2018 at K = 5. Covariate coverage (Polity, NAVCO, BMR) ends the hazard
  risk set earlier than that (see [Main hazard models](#main-hazard-models)).
- **Inflation scaling.** `GDP_DEFLATOR` has an extreme upper tail.
  Standardized over the full panel, one standard deviation is about 2,587
  percentage points, so its odds ratios are sensitive to a few hyperinflation
  episodes.

## Authors and contact

- Cedric Antunes, Fundação Getulio Vargas, São Paulo (FGV-CEPESP),
  cedric.antunes@fgv.br
- Maral Kichian, Graduate School of Public and International Affairs,
  University of Ottawa
- Christoph Zürcher, Graduate School of Public and International Affairs,
  University of Ottawa, christoph.zuercher@uottawa.ca

Questions about the code and data: Cedric Antunes.

Funding: SSHRC Insight Grant 435-2020-0141.
