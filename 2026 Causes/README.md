# 2026 Causes

Data and R code for work in progress on the causes of death behind the North–South divide in English mortality, 1981–2025.

It follows two papers:

- Kontopantelis E, Zhang X, Green M, Munford L, Barr B, Buchan I. **The north–south divide in English mortality, 1981–2024: a longitudinal population study.** *Lancet Public Health* 2026; 11: e847–56. https://doi.org/10.1016/S2468-2667(26)00195-7 – data and code in [2026](../2026/)
- Kontopantelis E, Buchan I, Webb RT, Ashcroft DM, Mamas MA, Doran T. **Disparities in mortality among 25–44-year-olds in England: a longitudinal, population-based study.** *Lancet Public Health* 2018; 3: e567–75. https://doi.org/10.1016/S2468-2667(18)30177-4

**Status: exploratory. Nothing here has been peer reviewed, and the definitions, data and code may change.**

## Files

| File | What it does |
|---|---|
| [1_cause_decomposition.R](1_cause_decomposition.R) | All ages, 1981–2025, on the cause definitions of the November 2026 ONS extract, with London separated from the rest of the South: standardised rates, gaps, rate ratios and excess deaths by cause, sex and age band |
| [2_like_for_like_2018_definitions.R](2_like_for_like_2018_definitions.R) | Ages 25–49 by cause and sex, 1981–2025, on the cause definitions of the 2018 paper, with the three sources of deaths checked against each other |
| [3_other_causes_split.R](3_other_causes_split.R) | The residual ‘other causes’ of script 1 split into categories that do not overlap, under 75, for 2015–19, 2020–24 and 2021–25 |
| [4_figures_by_period.R](4_figures_by_period.R) | Two charts from the output of script 2, as SVG and PNG: the North–South gap in standardised death rates and the percentage northern excess at ages 25–49, by cause and sex, in six periods from 1981–90 to 2023–25 |
| [5_contour_plots.R](5_contour_plots.R) | Contour plots from an output of script 1, as SVG and PNG: the percentage northern excess in every year and five-year age group, 1981–2025, for six cause groups and for persons, men and women. Each plot is drawn twice: once as a plain contour plot, and once with the cells that have too few deaths left grey, the cells with no clear excess marked, and colours that readers with any type of colour vision can tell apart |
| [6_pooled_cells_and_cohorts.R](6_pooled_cells_and_cohorts.R) | Pooled cells and birth cohorts from an output of script 1: the northern excess in five-year age groups and five-year periods, with exact intervals; death rates by age band and period for the North, the South, the South excluding London, and London; and age–period–cohort models of the North:South rate ratio for drug and alcohol deaths. Three charts, as SVG and PNG |
| [7_life_expectancy.R](7_life_expectancy.R) | Life expectancy from an output of script 1: life expectancy at birth in the North and the South, by sex, in every year and in ten periods; the gap between them divided among the ages and causes of death that make it up, with intervals; and the chance of dying between the ages of 25 and 65. Two charts, as SVG and PNG |
| [8_excess_over_time.R](8_excess_over_time.R) | The northern excess over time and the causes that make it up, from outputs of scripts 1 and 2 and NOMIS counts for the other ages: in three-year moving periods from 1981–83 to 2023–25, for four age bands and each sex, every cause group of the 2018 paper as percentage points of the northern excess and as a share of the North–South gap, with intervals. Three charts, as SVG and PNG |
| [9_inside_the_cause_groups.R](9_inside_the_cause_groups.R) | Inside the cause groups, from NOMIS counts for persons: ‘other causes’ in four age bands divided among eight further groups and what they leave unnamed; infant deaths within the gap under 25; the cancers and the respiratory disease behind the gap at 50–74 and at 75 and over; and the deaths that two cause groups share, which a stacked chart would count twice. Tables only |
| [10_cause_groups_counted_once.R](10_cause_groups_counted_once.R) | The main figures, from the December 2026 ONS extract, in which 18 cause groups count each death once and add up to all causes in every year from 1981. The extract is checked cell by cell against every other source. For three-year moving periods and six longer periods, eight age bands, each sex and persons, every cause group is given as percentage points of the northern excess and as a share of the North–South gap, with intervals; the northern excess within each cause group comes from the Poisson model of the 2026 paper. Four charts, as SVG and PNG |
| [11_cause_groups_rates_and_excess_deaths.R](11_cause_groups_rates_and_excess_deaths.R) | The measures of the 2018 paper on the 18 cause groups of the December 2026 extract: deaths, standardised death rates, rate ratios and numbers of excess deaths, by cause, sex and age, for ages 25–44 and each five-year age group from 25 to 49 as well as the wider bands, with London separated from the rest of the South. It also writes the deaths and populations of every cell for scripts 12 to 15. Tables only |
| [12_cause_groups_life_expectancy.R](12_cause_groups_life_expectancy.R) | Script 7 on the 18 cause groups: life expectancy at birth in the North and the South, and the gap between them divided among the ages and the cause groups that make it up, with intervals. Three charts, as SVG and PNG |
| [13_cause_groups_contour_plots.R](13_cause_groups_contour_plots.R) | Script 5 on the 18 cause groups: contour plots of the percentage northern excess in every year and five-year age group, 1981–2025, for all causes and ten cause bands, and for persons, men and women, each drawn in the two versions of script 5 |
| [14_cause_groups_pooled_cells_and_cohorts.R](14_cause_groups_pooled_cells_and_cohorts.R) | Script 6 on the 18 cause groups: the northern excess in five-year age groups and five-year periods, with exact intervals; death rates by age band and period for the North, the South, the South excluding London, and London; and age–period–cohort models of the North:South rate ratio for drug-related and alcohol-related deaths. Three charts, as SVG and PNG |
| [15_cause_groups_further_charts.R](15_cause_groups_further_charts.R) | Four further charts on the 18 cause groups, each drawn from tables written by scripts 11 and 12 or by its own first step: death rates at ages 25–49 in the North, the South outside London, and London, by year, for all causes and five cause bands; the age–period–cohort models of script 14 with suicide added, and their cohort effects; the North:South rate ratio at ages 25–49 and 50–74 in three-year moving periods for drug-related causes, alcohol-related causes and suicide; and the life expectancy gap of 2023–25 from each of the 18 groups, with the eight groups drawn together elsewhere as ‘other causes’ set out. As SVG and PNG |
| [16_slide_charts.R](16_slide_charts.R) | Nine of the main charts drawn again for slides, each at the size it takes on a 16:9 slide and with no text smaller than 18 points, from tables written by scripts 10, 11, 12 and 15: the northern excess at ages 25–49 by three-year period; death rates at ages 25–49 in the North, the South outside London, and London; the share of the North–South gap at ages 25–49 from each cause in 1981–90 and 2023–25; the cohort effects of script 15; the North:South rate ratio at ages 25–49 for cardiovascular disease; the rate ratios at ages 25–49 and 50–74 for drug-related causes, alcohol-related causes and suicide; the northern excess at ages 25–49 divided among nine cause groups, women and men, by three-year period; the share of the gap from ten cause groups at four ages in 2023–25, women and men; and the gap in life expectancy at birth from the same ten groups in 2023–25, women and men. As SVG and PNG |
| [data/](data/) | The input files below |

## Data

| File | Content | Source |
|---|---|---|
| `deathsnorthsouthlondon1981to2025.xlsx` | Deaths registered 1981–2025 by cause, region group (North, South, London), sex and five-year age group | Office for National Statistics, extract of November 2026, as supplied but saved without its password |
| `deathsnorthsouthlondon1981to2025causegroups.xlsx` | Deaths registered 1981–2025 in 18 cause groups that do not overlap, with all causes and deaths with any mention of obesity, by region group (North, South, London), sex and five-year age group | Office for National Statistics, extract of December 2026. Not stored here: scripts 10 and 11 look for it in `data/` under this name, saved without its password |
| `deathsnorthsouthdivideengland1981to2016.xlsx` | Deaths registered 1981–2016 by cause, North and South, sex and five-year age group – the data behind the 2018 paper | Office for National Statistics, extract of 2017 |
| `nomis_pop_nsl_1981_2025.csv` | Mid-year population estimates 1981–2025 by sex and 19 age groups (age codes 1–19 = under 1, 1–4, 5–9, then five-year groups to 85 and over) | ONS estimates from NOMIS table [NM_31_1](https://www.nomisweb.co.uk/datasets/pestnew), downloaded 14 November 2026; regions summed to North, South and London |
| `nomis_deaths_2018_definitions_by_sex.csv` | Deaths registered 2013–2025 at ages 25–49 by area, sex, year and five-year age group, for 20 series on the 2018 paper’s definitions | NOMIS table [NM_161_1](https://www.nomisweb.co.uk/datasets/mortsa), 15 November 2026 |
| `nomis_deaths_2018_definitions_other_ages_by_sex.csv` | Deaths registered 2013–2025 at ages under 25 and 50 and over by area, sex, year and age group, for eight series on the 2018 paper’s definitions and for deaths under 28 days | NOMIS table NM_161_1, 19 November 2026 |
| `nomis_other_ages_check_2026_definitions.csv` | Totals at those ages of accidents, alcohol-related deaths and drug poisoning on the definitions of the 2026 extract, by year and by age group, for checking NOMIS against it | NOMIS table NM_161_1, 19 November 2026 |
| `nomis_deaths_by_category_pooled.csv` | Deaths under 75, persons, pooled over 2015–19, 2020–24 and 2021–25, by series, area and age group | NOMIS table NM_161_1, 14 November 2026 |
| `nomis_deaths_by_category_pooled_75plus.csv` | Deaths at ages 75–79, 80–84, 85–89 and 90 and over, persons, pooled over the same three periods, by the same series and areas | NOMIS table NM_161_1, 19 November 2026 |
| `nomis_suicide_england_wales_2013_16.csv` | Suicides at ages 25–49 among residents of England and of Wales, by sex, 2013–2016 | NOMIS table NM_161_1, 15 November 2026 |
| `nomis_browser_scripts/` | The JavaScript that pulled the NOMIS deaths files, one script for each pull, with the ICD-10 codes requested for each series. Each runs in a browser console on www.nomisweb.co.uk | |

There are two ONS extracts of 2026. Below, ‘the 2026 extract’ is that of November, whose cause groups overlap; the December extract, whose cause groups count each death once, is named as such.

**‘South’ excludes London in both 2026 ONS files, the population file and the NOMIS files (area codes N, X and L).** The scripts build `South` (the rest of the South plus London, the definition used in the papers) and `SouthXL` (the South excluding London). In the 2017 ONS file ‘South’ includes London. The one exception is `nomis_deaths_2018_definitions_other_ages_by_sex.csv`, whose area `S` is the South including London.

Why NOMIS as well as the ONS extracts:

- **Populations.** The extracts hold deaths only. The ONS mid-year estimates on NOMIS give London separately and reach 2025. Summed to North and South, they are identical in every cell to the populations in the 2026 paper’s dataset for 1981–2021. For 2022–2024 they are the revised estimates that ONS published after the paper’s data were assembled, so all-cause results for those years differ slightly from the paper’s.
- **Deaths on the 2018 definitions.** The 2017 extract stops at 2016 and does not separate London, and the 2026 extract defines accidents, drug and alcohol deaths differently. NOMIS has every ICD-10 underlying cause from 2013. Script 8 takes those definitions to every age: from the 2017 extract to 2012 and from NOMIS from 2013.
- **The split of ‘other causes’.** The 2017 and November 2026 extracts hold only the named causes. NOMIS has the split from 2013, and for ages 75 and over too, added for script 9. The December 2026 extract holds it for every year from 1981: scripts 10 to 14 use that extract, and script 10 checks it against the NOMIS counts.

## Running the code

R 4 with the packages readxl, dplyr (1.1.0 or later), tidyr and readr, plus ggplot2 (3.4.0 or later) and svglite for the charts; the scripts install any that are missing. Set the working directory to this folder and run the scripts in order:

```r
setwd("path/to/2026 Causes")
source("1_cause_decomposition.R")              # about a minute
source("2_like_for_like_2018_definitions.R")   # a few seconds
source("3_other_causes_split.R")               # a few seconds; one of its checks reads an output of script 1
source("4_figures_by_period.R")                # a few seconds; draws from two outputs of script 2
source("5_contour_plots.R")                    # about half a minute; draws from an output of script 1
source("6_pooled_cells_and_cohorts.R")         # about a minute; draws from an output of script 1
source("7_life_expectancy.R")                  # about ten seconds; draws from an output of script 1
source("8_excess_over_time.R")                 # about half a minute; reads outputs of scripts 1 and 2
source("9_inside_the_cause_groups.R")          # a few seconds
source("10_cause_groups_counted_once.R")       # about four minutes; needs the December 2026 extract; compares its results with those of script 8 if that has been run
source("11_cause_groups_rates_and_excess_deaths.R")       # about a minute; needs the December 2026 extract; compares its rate ratios with those of script 10 if that has been run
source("12_cause_groups_life_expectancy.R")               # about half a minute; reads an output of script 11
source("13_cause_groups_contour_plots.R")                 # about a minute and a half; reads an output of script 11
source("14_cause_groups_pooled_cells_and_cohorts.R")      # about a minute; reads two outputs of script 11
source("15_cause_groups_further_charts.R")                # a few seconds; reads outputs of scripts 11 and 12, and compares its cohort models with those of script 14 if that has been run
source("16_slide_charts.R")                               # a few seconds; reads outputs of scripts 10, 11, 12 and 15
```

Each script writes CSV files to `output/`, which it creates, and prints its checks and a short summary. Script 4 writes its two charts there as SVG and PNG, with the numbers plotted and the captions as text. Scripts 5 to 8 do the same for their plots, in `output/contours/`, `output/pooled/`, `output/life_expectancy/` and `output/excess_over_time/`. Script 9 writes tables only, to `output/inside_the_cause_groups/`. Script 10 writes its tables, its four charts and their captions to `output/cause_groups/`. Scripts 11 to 14 write to `output/cause_groups_rates/`, `output/cause_groups_life_expectancy/`, `output/cause_groups_contours/` and `output/cause_groups_pooled/`, and script 15 writes its two tables, four charts and their captions to `output/cause_groups_further_charts/`. Script 16 writes nine charts sized for slides, with notes on what each shows, to `output/slide_charts/`. The header of each script lists its outputs and its methods. Outputs are not stored here.

The caption files of scripts 4 to 8 number their figures 1 to 11, in the order in which the scripts draw them. Those numbers label the outputs; they are not the figure numbers of a paper. The captions of scripts 10 to 15 and the notes of script 16 carry no figure numbers.

## Methods in brief

- **Areas.** North: North East, North West, Yorkshire and The Humber, East Midlands and West Midlands. South: East of England, South East, South West and London. London is also analysed on its own, against the rest of the South.
- **Rates** are directly standardised to the 2013 European Standard Population, per 100,000. Persons pool the sexes within each age group. A period rate pools deaths and populations over the years of the period.
- **Gap** = rate in area A minus rate in area B. **Ratio** = rate in A divided by rate in B. Script 1 also gives the **rate ratio** from the within-year Poisson model of the 2026 paper (deaths on area, age group and sex, with log population as offset).
- **Excess deaths** = deaths observed in A minus the deaths expected at B’s age- and sex-specific rates in the same year. A period figure is the mean of the annual figures.
- **Rate ratios and excess deaths on the 18 cause groups** (script 11). Deaths and person-years are pooled over a period: three-year moving periods and six longer periods. The rate ratio comes from the Poisson model of the 2026 paper (deaths on area and five-year age group, and sex for persons, with log person-years as offset). An age group or a sex with no deaths in either area is left out, and there is no ratio where one area has no deaths. Excess deaths are given in two ways. Observed minus expected: the deaths in A minus those expected at B’s rates in each age group and sex over the period; this adds up across cause groups, and its interval is for the total. As in the 2018 paper: deaths in A × (1 − 1 / rate ratio), with the limits of the rate ratio; this does not add up exactly across cause groups. The 2018 paper reported excess deaths by cause and five-year age group; the limits of its totals for each sex are the sums of the limits for the four age groups, which gives a wider interval than one for the total. Both measures here are totals over the period, with a figure per year beside them.
- **Intervals** are 95% and allow only for Poisson variation in the deaths, so they are too narrow: they ignore error in the population estimates and in the coding of causes.
- **Contour plots** (scripts 5 and 13) show the unadjusted rate ratio in each year and five-year age group, as a percentage excess: script 5 on the cause groups of the 2026 extract, script 13 on those of the December extract, with drug-related deaths from 1981. A single cell often holds few deaths. One version of each plot gives zero excess to cells with fewer than 20 deaths in the two areas together; the other leaves those cells grey and puts a dot on every cell whose excess cannot be told from zero at the 5% level, by an exact test that makes no allowance for the number of cells tested. In script 13 the contours are worked out on the full grid of years and age groups, so nothing is interpolated across a cell with no estimate, and the top of each cause’s colour scale follows one rule, given in the script.
- **Age–period–cohort models** (scripts 6, 14 and 15) are fitted to the North:South rate ratio in cells of five-year age group by five-year period. Given the deaths in a cell, the number in the North is binomial, so a logistic model with the log ratio of person-years as offset models the log rate ratio directly. Overdispersion is allowed for. A steady trend cannot be divided between period and cohort: it is given to cohort, and the tests of period and of cohort are tests of curvature. Scripts 6 and 14 fit drug deaths at ages 15–64 and alcohol deaths at ages 25–64 in 1996–2025; the December extract holds drug-related deaths from 1981, so script 14 could start earlier. Script 15 fits the models of script 14 again with suicide at ages 15–64 added. Cells of five-year age group by five-year period define ten-year birth cohorts that overlap.
- **Life expectancy** (scripts 7 and 12) is period life expectancy at birth from abridged life tables with 19 age groups, the last one open at 85. The gap between South and North is divided among the age groups by Arriaga’s method. His formula treats its two populations differently, so the answer depends a little on which is taken first: the contribution of an age group is the mean of the two answers, and both are in the output. Within an age group the contribution is shared among causes in proportion to their part of the difference in death rates: in script 7 on the cause groups of the 2026 extract, which overlap, and in script 12 on the 18 groups of the December extract, whose contributions add up to the gap. Intervals for life expectancy and the gap are Chiang’s; those for the contributions come from 2,000 simulated sets of deaths. Life expectancy, the gap and its division by age use deaths from all causes, so they are the same in the two scripts.
- **The northern excess over time** (script 8) is the gap in directly standardised rates as a percentage of the South’s rate from all causes, in three-year moving periods and four age bands. Each cause group contributes its own gap: in percentage points, which add up to the excess, and as a share of the gap, which add up to 100. A cause with a lower rate in the North contributes a negative amount. Shares are not drawn where the causes that narrow the gap offset more than a quarter of it. Intervals come from 10,000 simulated sets of deaths.
- **The main figures** (script 10) apply the method of script 8 to the 18 cause groups of the December 2026 extract, in three-year moving periods and six longer periods, for eight age bands, each sex and persons: 0–24, 25–49, 50–74, 75 and over, under 75, all ages, 25–44 (the ages of the 2018 paper) and 1–24 (which leaves out deaths in the first year of life). The charts draw respiratory disease, dementia and HIV as bands of their own and the smaller groups together as other causes; the output files give every group singly. Shares of the gap are drawn for 2023–25 only, when little of the gap is offset by causes that narrow it; over time the charts use percentage points. The northern excess drawn over time comes from standardised rates, because that form divides among causes. The northern excess within each cause group comes from the Poisson model of the 2026 paper (deaths on area and five-year age group, and sex for persons, with log population as offset). The script compares the two for all causes in every period and stops if they differ by three percentage points or more. It also recomputes the division among causes with three other sets of age weights in place of the European Standard Population – the person-years of the North (which gives observed minus expected deaths, the indirect form of standardisation), of the South, and of both together – and writes the results side by side.
- **Inside the cause groups** (script 9): the gap in one group of causes as a share of the gap it is part of, within an age band, for persons, from pooled NOMIS counts. Intervals come from the same kind of simulation.
- Deaths are counted by year of registration.

## Cause definitions

Script 1 uses the groups of the 2026 extract (ICD-10 shown; the ICD-9 codes for 1981–2000 are in the workbook’s ‘Definition’ sheet):

| Cause | ICD-10 codes |
|---|---|
| Cardiovascular | I00–I99 |
| Diabetes | E10–E14 |
| Accidents | V01–X59 |
| Suicide | X60–X84, Y10–Y34 |
| Alcohol-related | F10, G31.2, G62.1, I42.6, K29.2, K70, K73, K74 (excluding K74.3–K74.5), K86.0, X45, X65, Y15 |
| Other causes | All causes minus the five groups above |
| Drug poisoning (memo item, from 1993) | F11–F16, F18–F19, X40–X44, X60–X64, X85, Y10–Y14 |
| Obesity (memo item) | E66, any mention on the death certificate |

These groups overlap. Alcohol-related deaths include codes that also sit in cardiovascular (I42.6), accidents (X45) and suicide (X65, Y15), so ‘other causes’ subtracts those deaths twice. Drug poisoning cuts across accidents, suicide and other causes, which is why it is a memo item and not part of the sum.

Script 2 uses the groups of the 2017 extract, as in the 2018 paper:

| Series | Cause | ICD-10 codes |
|---|---|---|
| `DRUG18` | Drug-related (from 1993) | F11–F16, F18–F19, X40–X44, X85 |
| `ALC18` | Alcohol-related | As above without X65 |
| `SUI` | Suicide | X60–X84, Y10–Y34, so including intentional and undetermined drug and alcohol poisoning |
| `ACC18` | Accidents | V01–X59 excluding X40–X45 |
| `CVD` | Cardiovascular | I00–I99 |
| `DIAB` | Diabetes | E10–E14 |
| `CANCER` | Cancer | C00–C97 |
| `OTHER18` | Other causes (from 1993) | All causes minus the seven groups above |

Here only two codes are counted twice: I42.6 (alcohol-related and cardiovascular) and Y15 (alcohol-related and suicide). The memo series `OVL` holds them. The parts of ‘other’ – respiratory, digestive, mental and neurological, COVID-19 and the rest – are available from these sources from 2013 only.

Script 8 uses the groups of script 2 at every age. Suicide follows the ONS definition (intentional self-harm from age 10, undetermined intent from age 15), and drug-related deaths are a group of their own from 1993; before then they are within other causes. Script 9 measures how many deaths two groups share on each set of definitions.

Script 9 lists the eight further groups into which it divides ‘other causes’, and what it leaves unnamed, at the top of the script.

Script 3 lists its 21 categories and five groups, with their codes, at the top of the script and in the `description` column of its output.

Scripts 10 to 16 use the 18 groups of the December 2026 extract (ICD-10 shown; the ICD-9 codes for 1981–2000 are in the workbook’s ‘Definitions’ sheet):

| Cause group | ICD-10 codes |
|---|---|
| Drug-related | F11–F16, F18–F19, X40–X44, X85 |
| Alcohol-related | F10, G31.2, G62.1, I42.6, K29.2, K70, K73, K74 (excluding K74.3–K74.5), K86.0, X45 |
| Suicide | X60–X84, Y10–Y34, on the ONS definition: intentional self-harm from age 10, undetermined intent from age 15 |
| Accidents | V01–X59 excluding X40–X45 |
| Cardiovascular | I00–I99 excluding I42.6 |
| Diabetes | E10–E14 |
| Breast cancer | C50 |
| Other cancers | C00–C97 excluding C50 |
| Respiratory | J00–J99 |
| Digestive | K00–K93 excluding the alcohol codes |
| Dementia and Alzheimer’s disease | F01, F03, G30 |
| Other mental, behavioural and neurological | F00–F99 and G00–G99 excluding dementia and the alcohol and drug codes |
| Genitourinary | N00–N99 |
| Symptoms, signs and ill-defined causes | R00–R99 |
| Other external causes | X86–Y09, Y35–Y36, Y40–Y89, U50.9, and Y33.9 in 2001–2006 |
| COVID-19 | The ONS codes for deaths due to COVID-19 |
| HIV | B20–B24 |
| All other causes | Everything else. It holds deaths under 28 days, which carry no underlying cause, and deaths of undetermined intent below age 15 |

Each death is in one group. Accidental poisoning by drugs or alcohol is with drug-related or alcohol-related deaths, and poisoning that is intentional or of undetermined intent is with suicide. The named groups follow the 2018 paper, except that the two codes it counted twice are counted once: I42.6 with alcohol-related deaths and Y15 with suicide. The workbook also holds deaths with any mention of obesity, which overlap the groups and are not used. Scripts 12 to 14 draw ten cause bands, as the main figures do, and script 15 draws some of them: cardiovascular, respiratory, cancer (breast and other cancers), dementia, other causes (the eight remaining groups), HIV, alcohol-related, drug-related, suicide and accidents.

## Points to note about the data

1. **Drug poisoning before 1993.** The 2026 extract holds zeros for 1981–1992, when the series was not supplied. Script 1 treats them as missing.
2. **Suicide in the 2017 extract.** At ages 25–49 for 1981–2014 the 2017 extract has 44,890 suicides in the South, against 39,466 in the 2026 extract (13.7% more). The North has 38,917 in both, and 2015–16 are identical in both areas. In 2013 and 2014 the surplus is 206 and 140 deaths, close to the 194 and 119 suicides among residents of Wales in NOMIS. This has not yet been confirmed with ONS. Script 2 therefore takes suicide for 1981–2012 from the 2026 extract and writes the comparison to `like_for_like_suicide_*.csv`. The December 2026 extract holds the same suicides as the November extract in every cell.
3. **Alcohol-related deaths, 1981–2000.** The 2026 extract has 62,926, against 65,154 in the 2017 extract (3.4% fewer; 7.1% fewer at ages 25–49). The reason is not yet known. Script 2 uses the 2017 extract for those years; script 1 uses the 2026 extract. The December 2026 extract has 65,134, within 20 deaths of the 2017 extract, and script 10 uses it.
4. **NOMIS against the extracts.** Where they cover the same deaths they agree exactly or to within a few deaths; `like_for_like_validation.csv` gives every comparison.
5. **Suicide below age 10** is not in the 2026 extract and is set to zero.
6. **Deaths under 28 days** carry no underlying cause in the NOMIS table, so they fall within ‘other causes’. Scripts 8 and 9 show them separately. In the December 2026 extract they are within ‘all other causes’, and the extract does not divide deaths in the first year of life. Neonatal deaths are certified differently from other deaths and are often poorly certified. Scripts 10 and 11 therefore give ages 1–24 beside ages 0–24.
7. **The December 2026 extract against the other sources.** Its 18 groups add up to all causes in every area, sex, age group and year. All causes, suicide and diabetes are identical to the November extract in every cell. Where definitions coincide, it is within three deaths in any cell of the 2017 extract (1981–2016) and within one death in any cell of the NOMIS counts by year (2013–2025). Where definitions differ, the difference has the sign that the codes imply. `source_checks.csv`, written by script 10, gives every comparison. No second source covers the division of ‘other causes’ before 2013.
8. **London at ages 85 and over.** In counts pooled over several years, the December 2026 extract has a few more deaths at ages 85 and over in London than NOMIS has, and as many fewer in the rest of the South: up to 19 in a cell. The totals for the South agree to within two deaths.
9. **Changes in coding.** Causes are coded to ICD-9 to 2000 and to ICD-10 from 2001, and ONS changed how it selects the underlying cause in 1984, 1993, 2011 and 2014. These changes moved deaths between cause groups, most of all between respiratory disease, dementia and cardiovascular disease at older ages. They apply to North and South alike, but the trend in a single group across those years needs care.

## How the code was checked

- Script 1 checks its Poisson fit against `glm()`.
- Script 2 compares the sources of deaths cell by cell wherever two of them cover the same deaths, and recomputes the excess deaths published in the 2018 paper.
- Script 3 checks that its categories add up to all causes in every age group, area and period, and compares its NOMIS rates with the rates from the ONS extract.
- Script 5 was compared with contour plots of the same data drawn independently in Stata. Of the 15,390 points in the 18 plots, 96.6% fall in the same colour band and the rest in the band next to it, nearly all with values close to a cut. Its own drawing was then checked point by point: every cell is drawn in the colour that its value calls for. The colours of its second version were chosen by measuring colour differences in normal vision and under simulated colour-vision deficiency; the figures are in the header of the script.
- Script 6: its standardised rates agree with those of script 1 to three decimal places, and its age–period–cohort fits were reproduced with a second formulation (Poisson models with a separate baseline for every age group and period).
- Script 7 checks, as it runs, that its contributions add up to the gap, that Arriaga’s formula gives the same answer as replacing the death rates one age group at a time, and that the simulated interval for the gap agrees with Chiang’s. Life expectancy for England in 2021–23 comes to 79.2 years for men and 83.1 for women, against 79.1 and 83.0 in the ONS national life tables, which use single years of age. Its estimates were recomputed with separately written code and agree to the last decimal place written. The mean of Arriaga’s two answers was compared with a decomposition by continuous change (in the manner of Horiuchi, Wilmoth and Pletcher, 2008), which does not depend on which population is taken first: the age bands’ shares of the gap agree to within 0.1 percentage points, where the two answers themselves differ by up to 2.4.
- Script 8 compares its sources of deaths cell by cell wherever two of them cover the same deaths, and checks that its points add up to the excess and its shares to 100. Every estimate was reproduced by a separate calculation written in Python from the same inputs; the simulated intervals agree within simulation error.
- Script 9 checks that its categories add up to all causes in every age group, area and period. Its counts for ages 75 and over equal the sums over sex and year of the counts used by script 8, for all causes, cardiovascular disease, diabetes, cancer and suicide. Its estimates were reproduced by a separate calculation in Python.
- Script 10 checks, as it runs, that the 18 groups add up to all causes in every cell; compares the extract cell by cell with the other sources, and stops if causes defined alike differ by more than a few deaths or a difference in definition has the wrong sign; and checks that its points add up to the excess and its shares to 100 however the groups are put together. Every estimate, in all eight age bands, was reproduced by a separate calculation written in Python from the same inputs: the rates, points and shares agree to the last decimal place written, the simulated intervals agree within simulation error (a median difference of 1% of an interval’s width between two sets of 10,000 simulations), and the Poisson models, refitted by iteratively reweighted least squares, agree to the last decimal place written. The points under the other sets of age weights were reproduced in the same way, and the numbers written on the last chart were read back from the SVG file and compared with the table.
- Script 11 checks, as it runs, that the 18 groups add up to all causes in every cell, that the South equals the South excluding London plus London, that observed minus expected deaths add up across the groups, and that its rate ratios equal those of `glm()` in a sample of cells and those of script 10 in the six longer periods. For ages 25–44 in 2014–16 it has the deaths published in the 2018 paper: 18,825 in the North and 16,884 in the South. Every number in its two tables was reproduced by a separate calculation written in Python from the same inputs, with every Poisson model refitted, and agrees to the last decimal place written.
- Script 12 makes the checks of script 7 as it runs. Its life expectancies, the gap and the division of the gap by age equal those of script 7 in every figure written. Its life tables, Chiang’s intervals, Arriaga’s division in both directions and the division by cause were recomputed in Python and agree to the last decimal place written; the simulated intervals agree within simulation error.
- Script 13: every cell’s rate ratio, excess and exact test, the colour-scale tops and the summary table were recomputed in Python and agree. Each of the 33 plots of its second version was then read back from its SVG file: the number of cells drawn in each colour, the number of dots and the legend are those that the recomputed cells call for. Changing from ggplot2’s contour layer to contours worked out on the full grid left the shapes drawn unchanged, because no plot had cells to join across an empty year or age group.
- Script 14 checks its Poisson estimates against those of script 11 wherever the two give the same quantity. Its Lexis cells with their exact intervals and tests, its standardised rates, its Poisson estimates, and the deviances, dispersion, F tests and effects of its age–period–cohort models were recomputed in Python, the models with a different basis for the period curvature, and agree to the last decimal place written.
- Script 15 checks, as it runs, that its tables for drug-related and alcohol-related deaths equal those of script 14. Its models for suicide were recomputed in Python and agree to the last decimal place written. The numbers drawn in each chart were read back from the plot and equal the tables they come from. Run in a folder that held only the tables it reads, it wrote the same files.
- Script 16 checks, as it runs, that each table it reads has the rows it expects, with no missing values and every estimate inside its interval; that the nine shares of its third chart add up to 100; that the nine bands of its seventh chart add up to the northern excess from all causes in every period; that the ten shares of its eighth chart add up to 100 for each sex and age band; and that the ten groups of its ninth chart add up to the gap in life expectancy. Run in a folder that held only the outputs of scripts 10, 11, 12 and 15, it drew its nine charts with no text smaller than 18 points.

## Licence and attribution

The ONS workbooks are Crown copyright, reused under the [Open Government Licence](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/). Source: Office for National Statistics licensed under the Open Government Licence. The NOMIS files are extracts of ONS data from [NOMIS](https://www.nomisweb.co.uk/), reused under the same licence.
