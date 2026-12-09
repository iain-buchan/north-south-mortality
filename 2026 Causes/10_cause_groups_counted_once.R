# =====================================================================
# North-South divide in English mortality by cause of death, 1981-2025
# Script 10 of 16: the northern excess on cause groups that count each death once, from one source, and the main figures
#
# Iain Buchan, 3 Dec 2026. Exploratory work in progress; not peer reviewed.
#
# Why
#   The ONS extract of November 2026 has cause groups that overlap. Scripts 2, 8 and 9 therefore rebuilt
#   the groups of the 2018 paper from the 2017 extract and NOMIS, and could divide 'other causes' only
#   for persons and only from 2013. In December 2026 ONS supplied a further extract: 18 cause groups
#   that count each death once and add up to all causes, for every year from 1981 to 2025, by sex,
#   area and five-year age group. This script checks that extract against every other source, repeats
#   the analysis of script 8 on it with 'other causes' divided into their parts, and draws the main figures.
#
# The 18 cause groups (ICD-10, 2001-2025; the ICD-9 codes for 1981-2000 are in the workbook's 'Definitions' sheet)
#   Drug-related               F11-F16, F18-F19, X40-X44, X85
#   Alcohol-related            F10, G31.2, G62.1, I42.6, K29.2, K70, K73, K74 excluding K74.3-K74.5, K86.0, X45
#   Suicide                    X60-X84, Y10-Y34 (ONS definition: intentional self-harm from age 10, undetermined intent from age 15)
#   Accidents                  V01-X59 excluding X40-X45
#   Cardiovascular             I00-I99 excluding I42.6
#   Diabetes                   E10-E14
#   Breast cancer              C50
#   Other cancers              C00-C97 excluding C50
#   Respiratory                J00-J99
#   Digestive                  K00-K93 excluding the alcohol codes
#   Dementia and Alzheimer's disease              F01, F03, G30
#   Other mental, behavioural and neurological    F00-F99 and G00-G99 excluding dementia and the alcohol and drug codes
#   Genitourinary              N00-N99
#   Symptoms, signs and ill-defined causes        R00-R99
#   Other external causes      X86-Y09, Y35-Y36, Y40-Y89, U50.9, and Y33.9 in 2001-2006
#   COVID-19                   the ONS codes for deaths due to COVID-19
#   HIV                        B20-B24
#   All other causes           everything else. It holds deaths under 28 days, which carry no underlying cause, and
#                              deaths of undetermined intent below age 15, which the ONS definition of suicide leaves out.
#   The workbook also holds 'Obesity' (any mention on the death certificate). It overlaps the groups and is not used here.
#
# What it does (North v South including London; men, women and persons)
#   1  Reads the extract and checks it: every cell is present, and the 18 groups add up to all causes
#      in every area, sex, age group and year.
#   2  Compares it cell by cell with the extract of November 2026, the extract of 2017 and the NOMIS
#      counts, wherever two sources cover the same deaths, and writes the comparison out. Where a
#      definition differs, the difference must have the sign that the definitions imply.
#   3  Pools deaths and populations over three-year moving periods, 1981-83 to 2023-25, and over the six
#      longer periods of script 4, in eight age bands: 0-24, 25-49, 50-74, 75 and over, under 75, all ages,
#      25-44 (the ages of the 2018 paper) and 1-24 (which leaves out deaths in the first year of life,
#      whose causes are poorly certified).
#   4  For each period, age band and cause group takes the directly standardised death rates (2013
#      European Standard Population within the band), their gap (North minus South) and their ratio, and
#      expresses the gap in two ways, as script 8 does:
#        points  as a percentage of the South's death rate from all causes. The points of the cause
#                groups add up to the northern excess, and their base does not shrink when the gap does.
#        share   as a percentage of the gap from all causes. The shares add up to 100.
#      A cause group with a lower rate in the North has negative points and a negative share.
#      The sum of the points is the northern excess from standardised rates. The papers take the
#      northern excess from a Poisson model (6 below). The standardised form is used here because
#      it divides among causes; the two are compared for all causes in every period.
#      The same is done for groups taken together: cancer (breast and other); other causes as the
#      figures draw them, with and without dementia; the ten groups that the 2018 paper did not name;
#      drug-related deaths, alcohol-related deaths and suicide together; and all causes other than HIV.
#   5  95% intervals from 10,000 simulated sets of deaths: the deaths in each area, sex, age group and
#      cause group are drawn as Poisson counts around those observed in the period, and every measure
#      is recomputed each time. One set of draws serves every age band, and the draws for persons are
#      the sums of those for men and women. They allow for Poisson variation in the deaths only.
#      A ratio has no interval where any simulated rate in the South is zero.
#      Moving periods overlap, so neighbouring estimates are not independent.
#   6  The northern excess within each cause group from the Poisson model of the 2026 paper (deaths on
#      area and five-year age group, and sex for persons, with log population as offset), with a Wald
#      95% interval: for every series in the six longer periods, and for all causes in every period.
#   7  Shares mean little where the gap is small and causes pull in opposite directions. For each
#      period the files give how much of the gap is offset by cause groups that narrow it. Shares are
#      drawn only for 2023-25, where that is small; over time the figures use points.
#   8  How far the division among causes depends on the age weights. The points are recomputed with
#      the person-years of the North as weights (which gives observed minus expected deaths, the
#      indirect form of standardisation), with those of the South and with those of both areas
#      together, in place of the European Standard Population, and written out side by side.
#   9  Four figures:
#        the northern excess in points divided among causes, at ages 25-49 by sex;
#        the same in four age bands by sex. Both follow the layout of script 8, with respiratory
#        disease, dementia and HIV as bands of their own;
#        every cause group's share of the gap in 2023-25 with its interval, by age band and sex;
#        the northern excess within each cause at ages 25-49, by period and sex, from the Poisson
#        model (the layout of script 4).
#      Their captions carry no figure numbers: numbers belong to the paper that uses the figures.
#   Causes are coded to ICD-9 to 2000 and to ICD-10 from 2001. ONS also changed how it chose the
#   underlying cause in 1984, 1993, 2011 and 2014. These changes moved deaths between groups, most of
#   all between respiratory disease, dementia and cardiovascular disease at older ages, in both areas.
#
# Checks made when the script runs
#   The extract: its shape, and the groups against all causes in every cell.
#   Sources: see source_checks.csv. The script stops if causes defined alike differ by more than a
#   few deaths in any cell, or if a difference in definition has the wrong sign.
#   The points add up to the northern excess and the shares to 100, however the groups are put
#   together; the same period gives the same result in the moving and the longer series.
#   The Poisson fits must converge. If script 8 has been run, its results are compared with these.
#   The points recomputed with the standard age weights must equal those of the main table.
#   What the captions say of the figures is tested: where the remaining other causes lie under 25.
#
# Data (in ./data)
#   deathsnorthsouthlondon1981to2025causegroups.xlsx       ONS extract of December 2026 (saved without its password)
#   nomis_pop_nsl_1981_2025.csv                            ONS mid-year population estimates
#   deathsnorthsouthlondon1981to2025.xlsx                  ONS extract of November 2026, for the checks
#   deathsnorthsouthdivideengland1981to2016.xlsx           ONS extract of 2017, for the checks
#   nomis_deaths_2018_definitions_by_sex.csv               NOMIS NM_161_1, 2013-2025, ages 25-49, for the checks
#   nomis_deaths_2018_definitions_other_ages_by_sex.csv    the same for the other ages
#   nomis_deaths_by_category_pooled.csv, nomis_deaths_by_category_pooled_75plus.csv    NOMIS categories, persons, three periods
#
# Outputs (written to ./output/cause_groups)
#   source_checks.csv                     the extract against the other sources
#   deaths_by_cause_group.csv             deaths and population for every area, sex, age group and year
#   excess_by_cause_group_moving.csv      every measure for the three-year moving periods
#   excess_by_cause_group_periods.csv     the same for the six longer periods
#   comparison_with_script_8.csv          the eight groups of the 2018 paper here against script 8 (if script 8 has been run)
#   points_by_age_weights.csv             the points under four sets of age weights, for the moving periods
#   excess_by_cause_25_49, excess_by_cause_age_bands, share_by_cause_group_2023_25,
#   excess_within_cause_25_49_by_period   each as .svg and .png
#   cause_groups_captions.txt             the captions, as text
#   The figures carry no title or caption, so that captions can be set as text beside them.
#
# Needs: readxl, dplyr (1.1.0 or later), tidyr, readr, ggplot2 (3.4.0 or later), svglite (installed automatically if absent).
# About three minutes.
# =====================================================================

pkgs <- c("readxl", "dplyr", "tidyr", "readr", "ggplot2", "svglite")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
stopifnot(packageVersion("ggplot2") >= "3.4.0", packageVersion("dplyr") >= "1.1.0")
if (!isTRUE(l10n_info()[["UTF-8"]]))                     # the minus signs and dashes in the labels need a UTF-8 locale
  for (loc in c("en_GB.UTF-8", "C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break

# ---- configuration ---------------------------------------------------
ext_file   <- file.path("data", "deathsnorthsouthlondon1981to2025causegroups.xlsx")
pop_file   <- file.path("data", "nomis_pop_nsl_1981_2025.csv")
nov_file   <- file.path("data", "deathsnorthsouthlondon1981to2025.xlsx")
ext17_file <- file.path("data", "deathsnorthsouthdivideengland1981to2016.xlsx")
nomis_2549 <- file.path("data", "nomis_deaths_2018_definitions_by_sex.csv")
nomis_rest <- file.path("data", "nomis_deaths_2018_definitions_other_ages_by_sex.csv")
nomis_pool <- file.path("data", c("nomis_deaths_by_category_pooled.csv", "nomis_deaths_by_category_pooled_75plus.csv"))
in_script8 <- file.path("output", "excess_over_time", "excess_by_cause.csv")       # compared if present
outdir     <- file.path("output", "cause_groups")
fig_font   <- "Arial"
years <- 1981:2025
half  <- 1                                               # years either side of the middle year: three-year moving periods
mids  <- 1982:2024                                       # middle years, for 1981-83 to 2023-25
long_periods <- list("1981-90" = 1981:1990, "1991-2000" = 1991:2000, "2001-10" = 2001:2010,       # the periods of script 4, with the pandemic years set apart
                     "2011-19" = 2011:2019, "2020-22" = 2020:2022, "2023-25" = 2023:2025)
ages  <- c("<1", "01-04", "05-09", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49",
           "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85+")
esp   <- c(1000, 4000, 5500, 5500, 5500, 6000, 6000, 6500, 7000, 7000, 7000, 7000, 6500, 6000, 5500, 5000, 4000, 2500, 2500)      # 2013 European Standard Population
bands <- list("0-24" = 1:6, "25-49" = 7:11, "50-74" = 12:16, "75+" = 17:19, "<75" = 1:16, "All ages" = 1:19,
              "25-44" = 7:10, "1-24" = 2:6)              # 25-44: the ages of the 2018 paper; 1-24 leaves out the first year of life
four_bands <- names(bands)[1:4]
age_cols <- setNames(ages, c("a00", "a01_04", "a05_09", "a10_14", "a15_19", "a20_24", "a25_29", "a30_34", "a35_39", "a40_44", "a45_49",
                             "a50_54", "a55_59", "a60_64", "a65_69", "a70_74", "a75_79", "a80_84", "a85plus"))      # as named in the NOMIS files
minus <- intToUtf8(8722); dash <- intToUtf8(8211); apos <- intToUtf8(8217)

groups <- c(                                             # code = the label in the workbook's 'Data' sheet
  CVD = "Cardiovascular", DIAB = "Diabetes", BREAST = "Breast cancer", CANCER_OTH = "Other cancers", RESP = "Respiratory",
  DEMENTIA = "Dementia and Alzheimers disease", DIGEST = "Digestive", MENT_NEURO = "Other mental behavioural and neurological",
  GU = "Genitourinary", ILLDEF = "Symptoms signs and ill-defined causes", COVID = "COVID-19", HIV = "HIV",
  EXT_OTH = "Other external causes", REST = "All other causes", ALC = "Alcohol-related", DRUG = "Drug-related", SUI = "Suicide", ACC = "Accidents")
sets <- list(                                            # groups taken together
  CANCER    = c("BREAST", "CANCER_OTH"),
  OTHER     = c("DIAB", "DIGEST", "MENT_NEURO", "GU", "ILLDEF", "COVID", "EXT_OTH", "REST"),                       # other causes, as drawn for the four age bands
  OTHER_DEM = c("DIAB", "DIGEST", "MENT_NEURO", "GU", "ILLDEF", "COVID", "EXT_OTH", "REST", "DEMENTIA"),           # the same with dementia, as drawn for ages 25-49
  OTHER2018 = c("RESP", "DEMENTIA", "DIGEST", "MENT_NEURO", "GU", "ILLDEF", "COVID", "HIV", "EXT_OTH", "REST"),    # the causes that the 2018 paper did not name
  DAS       = c("DRUG", "ALC", "SUI"),
  NOT_HIV   = setdiff(names(groups), "HIV"))
series <- c(as.list(setNames(names(groups), names(groups))), sets)
cause_words <- c(groups, CANCER = "Cancer", OTHER = "Other causes", OTHER_DEM = "Other causes with dementia", OTHER2018 = "Causes not named in the 2018 paper",
                 DAS = "Drug-related, alcohol-related and suicide together", NOT_HIV = "All causes other than HIV", ALL = "All causes")
cause_words[c("DEMENTIA", "MENT_NEURO", "ILLDEF")] <- c(paste0("Dementia and Alzheimer", apos, "s disease"), "Other mental, behavioural and neurological",
                                                         "Symptoms, signs and ill-defined causes")
drawn_all   <- c("CVD", "RESP", "CANCER", "DEMENTIA", "OTHER", "HIV", "ALC", "DRUG", "SUI", "ACC")      # the bands drawn for the four age bands, bottom of the stack first
drawn_25_49 <- c("CVD", "RESP", "CANCER", "OTHER_DEM", "HIV", "ALC", "DRUG", "SUI", "ACC")             # at ages 25-49 dementia is too rare for a band of its own
paper_2018  <- c("CVD", "DIAB", "CANCER", "OTHER2018", "ALC", "DRUG", "SUI", "ACC")                    # the eight groups of the 2018 paper, for the comparison with script 8
for (part in list(drawn_all, drawn_25_49, paper_2018))                                                 # each way of putting the groups together counts every death once
  stopifnot(setequal(unlist(series[part]), names(groups)), !anyDuplicated(unlist(series[part])))
# Colours: eight hues from one documented palette, a light grey for other causes and a dark grey for HIV. In the order of
# the stack, neighbouring bands are at least 9 apart (OKLab distance x 100) for normal colour vision and under simulated
# protan and deutan deficiency, and the dark grey is at least 9 from every other band. Cardiovascular, cancer,
# alcohol-related, drug-related, suicide and accidents keep the colours of script 8.
band_cols <- c(CVD = "#6250D6", RESP = "#EB6834", CANCER = "#1BAF7A", DEMENTIA = "#C8322F", OTHER = "#CFCEC6", OTHER_DEM = "#CFCEC6", HIV = "#6F6E69",
               ALC = "#EDA100", DRUG = "#E87BA4", SUI = "#008300", ACC = "#2A78D6")
sex_cols   <- c(Women = "#2A78D6", Men = "#EB6834")      # as in script 4
offset_limit <- 25                                       # shares are drawn only where cause groups that narrow the gap offset no more than this percentage of it
wide_limit   <- 60                                       # no number is written beside a 95% interval wider than this many percentage points
n_sim <- 10000
seed  <- 20261202
ink <- "#0B0B0B"; ink2 <- "#52514E"; hair <- "#E1E0D9"

for (f in c(ext_file, pop_file, nov_file, ext17_file, nomis_2549, nomis_rest, nomis_pool))
  if (!file.exists(f)) stop("Cannot find '", f, "' from ", getwd(), " - setwd() to the '2026 Causes' folder.")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
span <- function(from, to) ifelse(from %/% 100 == to %/% 100, sprintf("%d-%02d", from, to %% 100), sprintf("%d-%d", from, to))      # 2023-25, 1999-2001
key <- c("area", "sex", "age", "year")

# ---- 1. the extract ---------------------------------------------------------------------------------
raw <- read_excel(ext_file, sheet = "Data")
stopifnot(identical(names(raw), c("Cause", "RegionGroup", "Sex", "Agegroup", as.character(years))))
raw <- raw %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "deaths") %>%
  transmute(cause = Cause, area = RegionGroup, sex = unname(c(Male = "M", Female = "F")[Sex]), age = Agegroup, year = as.integer(year), deaths = as.numeric(deaths))
stopifnot(nrow(raw) == 2262 * 45, !anyNA(raw), all(raw$age %in% ages), setequal(raw$area, c("North", "South", "London")),
          setequal(raw$cause, c("All causes", "Obesity", groups)), all(raw$deaths >= 0), all(raw$deaths == round(raw$deaths)),
          !any(duplicated(raw[, c("cause", key)])))
x3 <- expand_grid(cause = c("All causes", "Obesity", unname(groups)), area = c("North", "South", "London"), sex = c("M", "F"), age = ages, year = years) %>%
  left_join(raw, by = c("cause", key))
# The only cells absent from the workbook are suicides below age 10, which ONS does not produce: set to zero.
absent <- filter(x3, is.na(deaths))
stopifnot(all(absent$cause == "Suicide"), setequal(absent$age, ages[1:3]), nrow(absent) == 3 * 2 * 3 * length(years))
x3$deaths[is.na(x3$deaths)] <- 0
# the 18 groups add up to all causes in every cell, so each death is counted once; obesity lies outside the sum
sums <- x3 %>% group_by(area, sex, age, year) %>%
  summarise(all = deaths[cause == "All causes"], parts = sum(deaths[cause %in% groups]), obesity = deaths[cause == "Obesity"], .groups = "drop")
stopifnot(nrow(sums) == 3 * 2 * 19 * length(years), all(sums$parts == sums$all), sum(sums$obesity) > 0)
x3 <- x3 %>% mutate(series = ifelse(cause == "All causes", "ALL", ifelse(cause == "Obesity", "OBESITY", names(groups)[match(cause, groups)]))) %>%
  select(series, all_of(key), deaths)
south_with_london <- function(d) d %>% mutate(area = ifelse(area == "London", "South", area)) %>%
  group_by(across(all_of(setdiff(names(d), "deaths")))) %>% summarise(deaths = sum(deaths), .groups = "drop")
x2 <- south_with_london(x3)                              # South = the rest of the South plus London, as in the papers
stopifnot(nrow(x2) == 20 * 2 * 2 * 19 * length(years))

# ---- 2. the extract against the other sources, cell by cell -----------------------------------------
# A cell is an area, sex, age group and year, or an area, age group and period for the pooled NOMIS counts.
# 'alike': the two sources define the cause in the same way and should agree to within a few deaths.
# 'lower': the extract leaves out codes that the other source includes, so it can only be lower (a late amendment aside).
checks <- list()
versus <- function(check, cause, first, second, expect, note = "") {
  m <- inner_join(first %>% rename(first = deaths), second %>% rename(second = deaths), by = intersect(names(first), names(second)) %>% setdiff("deaths"))
  stopifnot(nrow(m) > 0, nrow(m) == nrow(first) | nrow(m) == nrow(second), !anyNA(m$first), !anyNA(m$second))
  checks[[length(checks) + 1]] <<- tibble(check, cause, expect, cells = nrow(m), deaths_extract = sum(m$first), deaths_other = sum(m$second),
                                          difference = sum(m$first - m$second), cells_differing = sum(m$first != m$second),
                                          largest_cell_difference = max(abs(m$first - m$second)), cells_extract_higher = sum(m$first > m$second), note)
}
pick <- function(d, s, ...) d %>% filter(series %in% s, ...) %>% group_by(across(all_of(setdiff(names(d), c("series", "deaths"))))) %>%
  summarise(deaths = sum(deaths), .groups = "drop")      # one series, or several added together

# 2a. the extract of November 2026: North, South without London and London
nov <- read_excel(nov_file, sheet = "Data") %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "deaths") %>%
  transmute(series = unname(c("All causes" = "ALL", Suicides = "SUI", Diabetes = "DIAB", Obesity = "OBESITY", Cardiovascular = "CVD", Accidents = "ACC", Alcohol = "ALC", Drugs = "DRUG")[Cause]),
            area = RegionGroup, sex = unname(c(Male = "M", Female = "F")[Sex]), age = Agegroup, year = as.integer(year), deaths = as.numeric(deaths))
stopifnot(!anyNA(nov), nrow(nov) == 894 * 45)
lab_a <- "a. extract of November 2026: North, South without London and London, by sex, age group and year"
versus(lab_a, "All causes", pick(x3, "ALL"), pick(nov, "ALL"), "alike")
versus(lab_a, "Suicide", pick(x3, "SUI", !age %in% ages[1:3]), pick(nov, "SUI"), "alike")
versus(lab_a, "Diabetes", pick(x3, "DIAB"), pick(nov, "DIAB"), "alike")
versus(lab_a, "Obesity, any mention (not used)", pick(x3, "OBESITY"), pick(nov, "OBESITY"), "alike")
versus(lab_a, "Cardiovascular", pick(x3, "CVD"), pick(nov, "CVD"), "lower", "the extract leaves out alcoholic cardiomyopathy (I42.6; 425.5), which is with alcohol-related deaths")
versus(lab_a, "Accidents", pick(x3, "ACC"), pick(nov, "ACC"), "lower", "the extract leaves out accidental poisoning by drugs and alcohol (X40-X45; E850-E858, E860)")
versus(lab_a, "Alcohol-related, 2001-2025", pick(x3, "ALC", year >= 2001), pick(nov, "ALC"), "lower", "the extract leaves out X65 and Y15, which are with suicide")
versus(lab_a, "Alcohol-related, 1981-2000", pick(x3, "ALC", year <= 2000), pick(nov, "ALC"), "higher", "the codes are listed alike, but the November extract holds fewer deaths: see README, point 3")
versus(lab_a, "Drug-related, 1993-2025", pick(x3, "DRUG", year >= 1993), pick(nov, "DRUG"), "lower", "the extract leaves out drug poisoning that is intentional or of undetermined intent, which is with suicide; the November extract has no series before 1993")

# 2b. the extract of 2017: North and South with London, 1981-2016, one sheet per cause (read as in script 8)
read_2017_sheet <- function(sheet) {
  x <- as.matrix(read_excel(ext17_file, sheet = sheet, col_names = FALSE, col_types = "text", range = cell_limits(c(1, 1), c(NA, NA)), .name_repair = "minimal"))
  hdr <- which(trimws(x[, 1]) == "Area")                             # the row of year headings
  females_from <- which(x[hdr - 1, ] == "Females")
  stopifnot(length(hdr) == 1, length(females_from) == 1, sum(x[hdr - 1, ] == "Males", na.rm = TRUE) == 1)
  yr   <- suppressWarnings(as.integer(x[hdr, ])); cols <- which(!is.na(yr))
  body <- x[(hdr + 1):nrow(x), , drop = FALSE]
  area <- trimws(body[, 1]); area[!area %in% c("North", "South")] <- NA
  area <- c(NA, area)[cummax(ifelse(is.na(area), 0L, seq_along(area))) + 1]    # carry the area label down
  age  <- trimws(body[, 2]); keep <- age %in% ages
  bind_rows(lapply(cols, function(j) tibble(cause = sheet, area = area[keep], sex = if (j < females_from) "M" else "F", age = age[keep],
                                            year = yr[j], deaths = as.numeric(body[keep, j])))) %>% filter(!is.na(deaths))      # suicide is blank below age 15
}
e17 <- bind_rows(lapply(setdiff(excel_sheets(ext17_file), c("Notes and terms & conditions", "Definition", "Geography")), read_2017_sheet)) %>%
  transmute(series = unname(c("All causes" = "ALL", Cardiovascular = "CVD", Diabetes = "DIAB", Accidents = "ACC", Drug = "DRUG", Suicide = "SUI", Alcohol = "ALC",
                              "Cancer (exc breast)" = "CANCER_OTH", "Breast cancer" = "BREAST", Obesity = "OBESITY")[cause]), area, sex, age, year, deaths)
stopifnot(nrow(e17) == 25872, !anyNA(e17), all(e17$year %in% 1981:2016))
lab_b <- "b. extract of 2017: North and South with London, by sex, age group and year, 1981-2016"
versus(lab_b, "All causes", pick(x2, "ALL", year <= 2016), pick(e17, "ALL"), "alike")
versus(lab_b, "Diabetes", pick(x2, "DIAB", year <= 2016), pick(e17, "DIAB"), "alike")
versus(lab_b, "Accidents", pick(x2, "ACC", year <= 2016), pick(e17, "ACC"), "alike")
versus(lab_b, "Drug-related, 1993-2016", pick(x2, "DRUG", year >= 1993, year <= 2016), pick(e17, "DRUG"), "alike", "the 2017 extract has no series before 1993")
versus(lab_b, "Breast cancer", pick(x2, "BREAST", year <= 2016), pick(e17, "BREAST"), "alike")
versus(lab_b, "Other cancers", pick(x2, "CANCER_OTH", year <= 2016), pick(e17, "CANCER_OTH"), "alike")
versus(lab_b, "Alcohol-related, 1981-2000", pick(x2, "ALC", year <= 2000), pick(e17, "ALC"), "alike", "all of the difference is in 1995")
versus(lab_b, "Alcohol-related, 2001-2016", pick(x2, "ALC", year >= 2001, year <= 2016), pick(e17, "ALC"), "lower", "the extract leaves out Y15, which is with suicide")
versus(lab_b, "Cardiovascular", pick(x2, "CVD", year <= 2016), pick(e17, "CVD"), "lower", "the extract leaves out alcoholic cardiomyopathy (I42.6; 425.5)")
versus(lab_b, "Suicide, North", pick(x2, "SUI", year <= 2016, area == "North", !age %in% ages[1:4]), pick(e17, "SUI", area == "North"), "alike")
versus(lab_b, "Suicide, South", pick(x2, "SUI", year <= 2016, area == "South", !age %in% ages[1:4]), pick(e17, "SUI", area == "South"), "lower", "the 2017 extract holds more suicides in the South in 1981-2014: see README, point 2")

# 2c. NOMIS by year, 2013-2025: ages 25-49 (North, South without London, London) and the other ages (North, South with London)
read_nomis <- function(file, areas) read_csv(file, show_col_types = FALSE) %>% pivot_longer(matches("^a[0-9]"), names_to = "age", values_to = "deaths") %>%
  mutate(age = unname(age_cols[age]), area = unname(areas[area]))
n25 <- read_nomis(nomis_2549, c(N = "North", X = "South", L = "London")) %>% pivot_wider(names_from = series, values_from = deaths)
stopifnot(!anyNA(n25), nrow(n25) == 3 * 2 * 5 * 13)
n25 <- bind_rows(n25 %>% transmute(series = "ALL", area, sex, age, year, deaths = ALL), n25 %>% transmute(series = "DRUG", area, sex, age, year, deaths = DRUG18),
                 n25 %>% transmute(series = "ALC", area, sex, age, year, deaths = ALC18 - c_Y15), n25 %>% transmute(series = "SUI", area, sex, age, year, deaths = SUI),
                 n25 %>% transmute(series = "ACC", area, sex, age, year, deaths = ACC18), n25 %>% transmute(series = "CVD", area, sex, age, year, deaths = CVD - c_I426),
                 n25 %>% transmute(series = "DIAB", area, sex, age, year, deaths = DIAB), n25 %>% transmute(series = "BREAST", area, sex, age, year, deaths = BREAST),
                 n25 %>% transmute(series = "CANCER_OTH", area, sex, age, year, deaths = CANCER_XB), n25 %>% transmute(series = "RESP", area, sex, age, year, deaths = RESP),
                 n25 %>% transmute(series = "DIGEST", area, sex, age, year, deaths = DIGEST_NONALC), n25 %>% transmute(series = "MENT", area, sex, age, year, deaths = MENT_NEURO),
                 n25 %>% transmute(series = "COVID", area, sex, age, year, deaths = COVID))
lab_c <- "c. NOMIS, ages 25-49: North, South without London and London, by sex, age group and year, 2013-2025"
y25 <- x3 %>% filter(year >= 2013, age %in% ages[bands[["25-49"]]])
for (s in c("ALL", "DRUG", "ALC", "SUI", "ACC", "CVD", "DIAB", "BREAST", "CANCER_OTH", "RESP", "DIGEST", "COVID"))
  versus(lab_c, cause_words[[s]], pick(y25, s), pick(n25, s), "alike", switch(s, ALC = "NOMIS: the 2018 definition less Y15", CVD = "NOMIS: I00-I99 less I42.6", COVID = "NOMIS: U07.1, U07.2 and U10.9", ""))
versus(lab_c, "Dementia with other mental, behavioural and neurological", pick(y25, c("DEMENTIA", "MENT_NEURO")), pick(n25, "MENT"), "alike", "NOMIS: F00-F99 and G00-G99 less the alcohol and drug codes")
nrest <- read_nomis(nomis_rest, c(N = "North", S = "South")) %>% filter(!is.na(age)) %>%
  mutate(series = unname(c(ALL = "ALL", CVD = "CVD", DIAB = "DIAB", CANCER = "CANCER", ALC18 = "ALC", DRUG18 = "DRUG", SUI = "SUI", ACC18 = "ACC", NEONATAL = "NEONATAL")[series]))
stopifnot(!anyNA(nrest), nrow(nrest) == 9 * 2 * 2 * 14 * 13)
lab_d <- "d. NOMIS, ages under 25 and 50 and over: North and South with London, by sex, age group and year, 2013-2025"
yrest <- x2 %>% filter(year >= 2013, !age %in% ages[bands[["25-49"]]])
for (s in c("ALL", "DRUG", "SUI", "ACC", "DIAB")) versus(lab_d, cause_words[[s]], pick(yrest, s), pick(nrest, s), "alike")
versus(lab_d, "Cancer", pick(yrest, sets$CANCER), pick(nrest, "CANCER"), "alike")
versus(lab_d, "Alcohol-related", pick(yrest, "ALC"), pick(nrest, "ALC"), "lower", "NOMIS: the 2018 definition, which includes Y15")
versus(lab_d, "Cardiovascular", pick(yrest, "CVD"), pick(nrest, "CVD"), "lower", "NOMIS: I00-I99, which includes I42.6")
versus(lab_d, "All other causes at ages under 1, against deaths under 28 days", pick(yrest, "REST", age == "<1"), pick(nrest, "NEONATAL", age == "<1"), "higher",
       "deaths under 28 days carry no underlying cause and must lie within all other causes")

# 2d. NOMIS categories for persons, pooled over three periods: North and South with London, 19 age groups
pool_years <- list("2015-19" = 2015:2019, "2020-24" = 2020:2024, "2021-25" = 2021:2025)
pool_ages  <- c(age_cols[1:18], a85_89 = "85+", a90plus = "85+")
npool3 <- bind_rows(lapply(nomis_pool, function(f) read_csv(f, show_col_types = FALSE) %>% pivot_longer(matches("^a[0-9]"), names_to = "age", values_to = "deaths"))) %>%
  mutate(age = unname(pool_ages[age]), area = unname(c(N = "North", X = "South", L = "London")[area])) %>%
  group_by(period, series, area, age) %>% summarise(deaths = sum(deaths), .groups = "drop")          # 85-89 and 90 and over together
stopifnot(!anyNA(npool3), setequal(npool3$period, names(pool_years)))
npool <- south_with_london(npool3)
pooled <- function(d) bind_rows(lapply(names(pool_years), function(p) d %>% filter(year %in% pool_years[[p]]) %>% group_by(period = p, series, area, age) %>%
                                         summarise(deaths = sum(deaths), .groups = "drop")))
ypool <- pooled(x2 %>% filter(series != "OBESITY")); ypool3 <- pooled(x3 %>% filter(series == "ALL"))
lab_e <- "e. NOMIS categories, persons: North and South with London, by age group, pooled over 2015-19, 2020-24 and 2021-25"
versus(lab_e, "All causes", pick(ypool, "ALL"), pick(npool, "ALL"), "alike")
versus(lab_e, "Respiratory", pick(ypool, "RESP"), pick(npool, "RESP"), "alike")
versus(lab_e, cause_words[["DEMENTIA"]], pick(ypool, "DEMENTIA"), pick(npool, "DEMENTIA"), "alike")
versus(lab_e, "Digestive", pick(ypool, "DIGEST"), pick(npool, c("LIVER_NONALC", "DIGEST_OTH")), "alike")
versus(lab_e, cause_words[["MENT_NEURO"]], pick(ypool, "MENT_NEURO"), pick(npool, c("MENT_OTH", "NERVOUS")), "alike")
versus(lab_e, "Genitourinary", pick(ypool, "GU"), pick(npool, "GU"), "alike")
versus(lab_e, cause_words[["ILLDEF"]], pick(ypool, "ILLDEF"), pick(npool, "ILLDEF"), "alike")
versus(lab_e, "COVID-19", pick(ypool, "COVID"), pick(npool, "COVID"), "alike", "NOMIS: U07.1, U07.2 and U10.9")
versus(lab_e, "HIV, 2021-25", pick(ypool, "HIV", period == "2021-25"), pick(npool, "m_HIV", period == "2021-25"), "alike")
versus(lab_e, "Breast cancer, 2021-25", pick(ypool, "BREAST", period == "2021-25"), pick(npool, "m_BREAST", period == "2021-25"), "alike")
rest_nomis <- c("INFECT", "NEO_OTH", "ENDO_NONDIAB", "BLOOD", "MSK_SKIN", "PERI_CONG_PREG", "EYE_EAR", "U_OTH", "NEONATAL")
versus(lab_e, "Other external causes", pick(ypool, "EXT_OTH"), pick(npool, "EXT_OTH"), "lower",
       "the NOMIS category also holds X85 (with drug-related deaths in the extract) and, below age 15, deaths of undetermined intent (with all other causes in the extract)")
versus(lab_e, "All other causes and HIV", pick(ypool, c("REST", "HIV")), pick(npool, rest_nomis), "higher",
       "the extract also holds, below age 15, the deaths of undetermined intent that the NOMIS category of other external causes holds")
versus(lab_e, "All other causes, HIV and other external causes", pick(ypool, c("REST", "HIV", "EXT_OTH")), pick(npool, c(rest_nomis, "EXT_OTH")), "lower", "the NOMIS categories also hold X85")
versus("f. NOMIS, persons: North, South without London and London, by age group, pooled over the same periods", "All causes", pick(ypool3, "ALL"), pick(npool3, "ALL"), "alike",
       "at ages 85 and over a few deaths are in London in the extract and in the rest of the South in NOMIS")
checks <- bind_rows(checks)
ok <- function(...) { r <- checks %>% filter(...); stopifnot(nrow(r) > 0); r }
stopifnot(nrow(checks) == 9 + 11 + 13 + 9 + 13 + 1,
          all(ok(substr(check, 1, 1) == "a", expect == "alike")$cells_differing == 0),             # the November extract: identical where defined alike
          all(ok(substr(check, 1, 1) %in% c("b", "c", "d", "e"), expect == "alike")$largest_cell_difference <= 3),      # the other sources: within a few deaths in every cell
          all(ok(substr(check, 1, 1) == "f")$largest_cell_difference <= 25),
          all(ok(expect == "lower")$difference < 0), all(ok(expect == "higher")$difference > 0),
          all(ok(substr(check, 1, 1) == "a", expect == "lower", !grepl("Drug", cause))$cells_extract_higher == 0),
          all(ok(substr(check, 1, 1) %in% c("a", "d"), expect == "lower")$cells_extract_higher <= 4),
          ok(grepl("under 28 days", cause))$cells_extract_higher == ok(grepl("under 28 days", cause))$cells)
write_csv(checks, file.path(outdir, "source_checks.csv"))

# ---- 3. deaths and populations as arrays --------------------------------------------------------------
pop <- read_csv(pop_file, show_col_types = FALSE) %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "pop") %>%
  transmute(area = ifelse(area == "London", "South", area), sex, age = ages[age], year = as.integer(year), pop = as.numeric(pop)) %>%
  group_by(area, sex, age, year) %>% summarise(pop = sum(pop), .groups = "drop")
stopifnot(nrow(pop) == 2 * 2 * 19 * length(years), !anyNA(pop), all(pop$pop > 0))
dn <- list(area = c("North", "South"), sex = c("M", "F"), age = ages, cause = names(groups), year = as.character(years))
D <- array(NA_real_, lengths(dn), dn); P <- array(NA_real_, lengths(dn[-4]), dn[-4])
g <- x2 %>% filter(series %in% names(groups))
D[cbind(match(g$area, dn$area), match(g$sex, dn$sex), match(g$age, ages), match(g$series, names(groups)), match(g$year, years))] <- g$deaths
P[cbind(match(pop$area, dn$area), match(pop$sex, dn$sex), match(pop$age, ages), match(pop$year, years))] <- pop$pop
all_causes <- x2 %>% filter(series == "ALL")
A <- array(NA_real_, lengths(dn[-4]), dn[-4]); A[cbind(match(all_causes$area, dn$area), match(all_causes$sex, dn$sex), match(all_causes$age, ages), match(all_causes$year, years))] <- all_causes$deaths
stopifnot(!anyNA(D), !anyNA(P), !anyNA(A), all(apply(D, c(1, 2, 3, 5), sum) == A))               # again: the groups add up to all causes
write_csv(x2 %>% filter(series != "OBESITY") %>% mutate(series = factor(series, c("ALL", names(groups)))) %>% arrange(series) %>%
            pivot_wider(names_from = series, values_from = deaths) %>% left_join(pop, by = key) %>% arrange(area, desc(sex), match(age, ages), year) %>%
            select(area, sex, age, year, population = pop, all_causes = ALL, all_of(names(groups))) %>% rename_with(~ tolower(.x), all_of(names(groups))),
          file.path(outdir, "deaths_by_cause_group.csv"))

# ---- 4. the excess and its parts in one period -----------------------------------------------------
z975 <- qnorm(0.975)
n_age <- length(ages); n_cause <- length(groups)
lim <- function(v) quantile(v, c(0.025, 0.975), names = FALSE)
draw <- function(d) matrix(rpois(n_sim * length(d), rep(as.vector(d), each = n_sim)), n_sim)      # simulated deaths, one row for each set; columns are age groups within causes
unfitted <- 0                                            # Poisson models that could not be fitted because one area had no deaths
model_excess <- function(dl, pl, idx) {                   # dl, pl: for each sex in the model, deaths in one series and populations, by area and age group. The model of the 2026 paper.
  x <- bind_rows(lapply(names(dl), function(s) data.frame(deaths = c(dl[[s]]["North", idx], dl[[s]]["South", idx]), pop = c(pl[[s]]["North", idx], pl[[s]]["South", idx]),
                                                          north = rep(1:0, each = length(idx)), age = rep(idx, 2), sex = s)))
  if (sum(x$deaths[x$north == 1]) == 0 || sum(x$deaths[x$north == 0]) == 0) { unfitted <<- unfitted + 1; return(c(NA, NA, NA)) }
  x <- x[x$age %in% x$age[x$deaths > 0] & x$sex %in% x$sex[x$deaths > 0], ]                      # an age group or a sex with no deaths in either area carries no information
  f <- if (length(unique(x$age)) > 1) "deaths ~ north + factor(age)" else "deaths ~ north"
  if (length(unique(x$sex)) > 1) f <- paste(f, "+ sex")
  m <- glm(as.formula(f), family = poisson, offset = log(pop), data = x, control = glm.control(epsilon = 1e-10, maxit = 100))
  stopifnot(m$converged)
  # glm() stops when the deviance has settled, which leaves the last digits of an estimate from very few deaths unsettled. Three
  # further steps of the same iteration make the estimate and its standard error exact to rounding (as in scripts 1 and 11).
  X <- model.matrix(m); k <- ncol(X); b <- coef(m); off <- log(x$pop)
  for (i in 1:3) { eta <- drop(X %*% b); mu <- exp(eta + off); wf <- lm.wfit(X, eta + (x$deaths - mu) / mu, mu); b <- wf$coefficients }
  stopifnot(wf$rank == k, all(wf$qr$pivot == seq_len(k)))
  j <- match("north", colnames(X)); se <- sqrt(chol2inv(wf$qr$qr[seq_len(k), seq_len(k), drop = FALSE])[j, j]); b <- b[[j]]
  100 * (exp(c(b, b - z975 * se, b + z975 * se)) - 1)
}
analyse <- function(yrs, period, mid_year, model_for) {   # model_for: the series whose Poisson model is fitted
  yi <- match(yrs, years); stopifnot(!anyNA(yi))
  d <- apply(D[, , , , yi, drop = FALSE], 1:4, sum)      # deaths by area, sex, age group and cause, pooled over the period
  p <- apply(P[, , , yi, drop = FALSE], 1:3, sum)        # person-years by area, sex and age group
  sim <- lapply(c(M = "M", F = "F"), function(s) {       # its own random numbers for each period and sex, so that no result depends on what else is computed
    set.seed(seed + 1000 * yrs[1] + 10 * length(yrs) + (s == "M"))
    list(North = draw(d["North", s, , ]), South = draw(d["South", s, , ])) })
  sexes_in <- list(men = "M", women = "F", persons = c("M", "F"))
  bind_rows(lapply(names(sexes_in), function(sx) {
    ss <- sexes_in[[sx]]
    dd <- if (length(ss) == 1) d[, ss, , ] else d[, "M", , ] + d[, "F", , ]                    # area x age group x cause
    pp <- if (length(ss) == 1) p[, ss, ] else p[, "M", ] + p[, "F", ]                          # area x age group
    sN <- if (length(ss) == 1) sim[[ss]]$North else sim$M$North + sim$F$North
    sS <- if (length(ss) == 1) sim[[ss]]$South else sim$M$South + sim$F$South
    bind_rows(lapply(names(bands), function(b) {
      idx <- bands[[b]]; k <- 1e5 * esp[idx] / sum(esp[idx])                                    # weights of the standard population within the band, to a rate per 100,000
      kN <- k / pp["North", idx]; kS <- k / pp["South", idx]
      rN <- as.vector(kN %*% dd["North", idx, ]); rS <- as.vector(kS %*% dd["South", idx, ])    # standardised rates by cause group
      cols <- function(j) as.vector(outer(idx, (j - 1) * n_age, "+"))                          # the columns of the simulated deaths for cause group j in this band
      mN <- vapply(seq_len(n_cause), function(j) as.vector(sN[, cols(j), drop = FALSE] %*% kN), numeric(n_sim))      # simulated standardised rates, one column for each cause group
      mS <- vapply(seq_len(n_cause), function(j) as.vector(sS[, cols(j), drop = FALSE] %*% kS), numeric(n_sim))
      south <- sum(rS); whole <- sum(rN) - sum(rS); sim_south <- rowSums(mS); sim_whole <- rowSums(mN) - sim_south      # the South's rate and the gap, from all causes
      line <- function(code, kind, j) {
        n <- sum(rN[j]); s <- sum(rS[j]); vN <- rowSums(mN[, j, drop = FALSE]); vS <- rowSums(mS[, j, drop = FALSE]); gap <- lim(vN - vS)
        ratio <- if (s > 0 && all(vS > 0)) lim(vN / vS) else c(NA, NA)                         # no interval where a simulated rate in the South is zero
        pts <- lim(100 * (vN - vS) / sim_south); shr <- if (kind == "all") c(NA, NA) else lim(100 * (vN - vS) / sim_whole)
        mod <- if (code %in% model_for) model_excess(lapply(setNames(ss, ss), function(s) apply(d[, s, , j, drop = FALSE], c(1, 3), sum)), lapply(setNames(ss, ss), function(s) p[, s, ]), idx) else c(NA, NA, NA)
        data.frame(code, kind, deaths_north = sum(dd["North", idx, j]), deaths_south = sum(dd["South", idx, j]), rate_north = n, rate_south = s,
                   gap = n - s, gap_lo = gap[1], gap_hi = gap[2], ratio = if (s > 0) n / s else NA, ratio_lo = ratio[1], ratio_hi = ratio[2],
                   points = 100 * (n - s) / south, points_lo = pts[1], points_hi = pts[2], share = 100 * (n - s) / whole, share_lo = shr[1], share_hi = shr[2],
                   model_excess = mod[1], model_lo = mod[2], model_hi = mod[3])
      }
      bind_rows(c(lapply(names(groups), function(code) line(code, "group", match(code, names(groups)))),
                  lapply(names(sets), function(code) line(code, "groups together", match(sets[[code]], names(groups)))),
                  list(line("ALL", "all", seq_len(n_cause))))) %>% mutate(sex = sx, band = b)
    }))
  })) %>% mutate(period = period, mid_year = mid_year)
}
finish <- function(r) r %>% group_by(sex, band, period) %>%
  mutate(offset = -sum(pmin(share[kind == "group"], 0))) %>% ungroup() %>%      # how much of the gap is offset by cause groups that narrow it, %
  mutate(words = unname(cause_words[code]))
moving <- finish(bind_rows(lapply(mids, function(mid) analyse((mid - half):(mid + half), span(mid - half, mid + half), mid, "ALL"))))
longer <- finish(bind_rows(lapply(names(long_periods), function(p) analyse(long_periods[[p]], p, NA, c(names(series), "ALL")))))

# ---- 5. checks -------------------------------------------------------------------------------------------
n_series <- length(series) + 1
stopifnot(nrow(moving) == length(mids) * 3 * length(bands) * n_series, nrow(longer) == length(long_periods) * 3 * length(bands) * n_series,
          !anyNA(moving[, c("gap", "points", "points_lo", "points_hi", "share")]), !anyNA(moving$model_excess[moving$code == "ALL"]))
adds_up <- function(r, part) {                           # the points of these series add up to the northern excess and their shares to 100
  s <- r %>% group_by(sex, band, period) %>% summarise(p = sum(points[code %in% part]) - points[code == "ALL"], s = sum(share[code %in% part]) - 100, n = sum(code %in% part), .groups = "drop")
  all(s$n == length(part)) && max(abs(c(s$p, s$s))) < 1e-8
}
for (r in list(moving, longer)) {
  d <- r %>% group_by(sex, band, period) %>% summarise(north = sum(deaths_north[kind == "group"]) - deaths_north[code == "ALL"], south = sum(deaths_south[kind == "group"]) - deaths_south[code == "ALL"], .groups = "drop")
  stopifnot(adds_up(r, names(groups)), adds_up(r, drawn_all), adds_up(r, drawn_25_49), adds_up(r, paper_2018), adds_up(r, c("NOT_HIV", "HIV")), all(d$north == 0), all(d$south == 0))
}
same <- inner_join(moving, longer, by = c("sex", "band", "period", "code"), suffix = c("", "_l"))                                                             # 2020-22 and 2023-25 are in both
stopifnot(nrow(same) == 2 * 3 * length(bands) * n_series, isTRUE(all.equal(same$points_lo, same$points_lo_l)), isTRUE(all.equal(same$share_hi, same$share_hi_l)))
model_gap <- moving %>% filter(code == "ALL") %>% summarise(largest = max(abs(points - model_excess)), mean = mean(abs(points - model_excess)))
stopifnot(model_gap$largest < 3)                         # the excess from standardised rates and from the model stay close

# ---- 6. the numbers ------------------------------------------------------------------------------------
fx <- function(v, d) ifelse(is.na(v), NA_character_, formatC(round(v, d) + 0, format = "f", digits = d))      # numbers for the file, as text with fixed decimals: no 1e-04 and no -0
band_label <- function(b) ifelse(b == "75+", "75 and over", ifelse(b == "<75", "under 75", ifelse(b == "All ages", "all ages", b)))
cause_order <- unname(cause_words[c("ALL", names(groups), names(sets))])
tidy <- function(r) r %>% mutate(ages = band_label(band), cause = factor(words, cause_order)) %>%
  arrange(match(sex, c("men", "women", "persons")), match(band, names(bands)), mid_year, match(period, names(long_periods)), cause) %>%
  transmute(sex, ages, period, mid_year, cause, kind, deaths_north, deaths_south, rate_north = fx(rate_north, 4), rate_south = fx(rate_south, 4),
            gap = fx(gap, 4), gap_lo = fx(gap_lo, 4), gap_hi = fx(gap_hi, 4), rate_ratio = fx(ratio, 4), ratio_lo = fx(ratio_lo, 4), ratio_hi = fx(ratio_hi, 4),
            excess_points = fx(points, 2), points_lo = fx(points_lo, 2), points_hi = fx(points_hi, 2), share_of_gap_pct = fx(share, 1), share_lo = fx(share_lo, 1), share_hi = fx(share_hi, 1),
            gap_offset_pct = fx(offset, 1), model_excess_pct = fx(model_excess, 2), model_lo = fx(model_lo, 2), model_hi = fx(model_hi, 2))
stopifnot(!anyNA(tidy(moving)$cause), !anyNA(tidy(longer)$cause))
write_csv(tidy(moving), file.path(outdir, "excess_by_cause_group_moving.csv"), na = "")
write_csv(tidy(longer) %>% select(-mid_year), file.path(outdir, "excess_by_cause_group_periods.csv"), na = "")

# against script 8, which drew the eight groups of the 2018 paper from the 2017 extract and NOMIS
versus8 <- NULL
if (file.exists(in_script8)) {
  old <- read_csv(in_script8, show_col_types = FALSE) %>% transmute(sex, band = ifelse(ages == "75 and over", "75+", ages), period, cause, points8 = excess_points, share8 = share_of_gap_pct)
  versus8 <- moving %>% filter(code %in% c(paper_2018, "ALL", "DAS"), sex != "persons", band %in% four_bands) %>%
    transmute(sex, band, period, mid_year, cause = ifelse(code == "OTHER2018", "Other causes", words), points, share) %>%      # script 8 calls them other causes
    left_join(old, by = c("sex", "band", "period", "cause")) %>%
    mutate(note = ifelse(is.na(points8), "not in script 8: drug-related deaths were within other causes before 1993-95", ifelse(cause == "Other causes" & mid_year < 1994, "script 8: with drug-related deaths", "")))
  stopifnot(nrow(versus8) == length(mids) * 2 * 4 * 10, all(is.na(versus8$points8) == (versus8$cause %in% cause_words[c("DRUG", "DAS")] & versus8$mid_year < 1994)))
  write_csv(versus8 %>% transmute(sex, ages = band_label(band), period, cause, excess_points = fx(points, 2), script_8_points = fx(points8, 2), difference = fx(points - points8, 2),
                                  share_of_gap_pct = fx(share, 1), script_8_share = fx(share8, 1), note), file.path(outdir, "comparison_with_script_8.csv"), na = "")
}

# ---- 7. how far the division among causes depends on the age weights -----------------------------------
# The points are recomputed with three other sets of weights for the age groups of a band, in place of the 2013 European
# Standard Population: the person-years of the North (which gives observed minus expected deaths, the indirect form of
# standardisation), those of the South, and those of both areas together.
sexes_in <- list(men = "M", women = "F", persons = c("M", "F"))
reweighted <- bind_rows(lapply(mids, function(mid) {
  yi <- match((mid - half):(mid + half), years)
  d <- apply(D[, , , , yi, drop = FALSE], 1:4, sum); p <- apply(P[, , , yi, drop = FALSE], 1:3, sum)      # pooled over the period, as in analyse()
  bind_rows(lapply(names(sexes_in), function(sx) {
    ss <- sexes_in[[sx]]
    dd <- if (length(ss) == 1) d[, ss, , ] else d[, "M", , ] + d[, "F", , ]                    # area x age group x cause
    pp <- if (length(ss) == 1) p[, ss, ] else p[, "M", ] + p[, "F", ]                          # area x age group
    bind_rows(lapply(names(bands), function(b) {
      idx <- bands[[b]]
      gap_by_age <- dd["North", idx, ] / pp["North", idx] - dd["South", idx, ] / pp["South", idx]      # the gap in the rate of each age group, by cause group
      south_rate <- rowSums(dd["South", idx, ]) / pp["South", idx]                                      # the South's rate from all causes in each age group
      w <- cbind(european_standard = esp[idx], north = pp["North", idx], south = pp["South", idx], both_areas = pp["North", idx] + pp["South", idx])
      pts <- 100 * sweep(t(gap_by_age) %*% w, 2, as.vector(south_rate %*% w), "/")                      # cause group x set of weights
      out <- rbind(pts, t(vapply(sets, function(m) colSums(pts[m, , drop = FALSE]), numeric(ncol(w)))), ALL = colSums(pts))
      data.frame(sex = sx, band = b, period = span(mid - half, mid + half), mid_year = mid, code = rownames(out), out, row.names = NULL)
    }))
  }))
}))
agree <- inner_join(reweighted, moving, by = c("sex", "band", "period", "code"))
stopifnot(nrow(reweighted) == nrow(moving), nrow(agree) == nrow(moving), !anyNA(reweighted), max(abs(agree$european_standard - agree$points)) < 1e-8)      # the standard weights give the points above
write_csv(reweighted %>% mutate(ages = band_label(band), cause = factor(unname(cause_words[code]), cause_order)) %>%
            arrange(match(sex, c("men", "women", "persons")), match(band, names(bands)), mid_year, cause) %>%
            transmute(sex, ages, period, cause, points_european_standard = fx(european_standard, 2), points_weights_north = fx(north, 2),
                      points_weights_south = fx(south, 2), points_weights_both_areas = fx(both_areas, 2)), file.path(outdir, "points_by_age_weights.csv"))
# for men and women: how far the other weights move the excess from all causes, the points of the bands drawn, and their shares of the gap in 2023-25
drift <- reweighted %>% filter(sex != "persons") %>% pivot_longer(c(north, south, both_areas), names_to = "weights", values_to = "other") %>%
  group_by(sex, band, period, weights) %>% mutate(share_moved = 100 * abs(other / other[code == "ALL"] - european_standard / european_standard[code == "ALL"])) %>% ungroup() %>%
  mutate(moved = abs(other - european_standard)) %>% group_by(ages = factor(band_label(band), band_label(names(bands)))) %>%
  summarise(excess_largest = max(moved[code == "ALL"]), excess_mean = mean(moved[code == "ALL"]), cause_points_largest = max(moved[code %in% drawn_all]),
            cause_share_2023_25_largest = max(share_moved[code %in% drawn_all & period == "2023-25"]), .groups = "drop")

# ---- 8. figures -------------------------------------------------------------------------------------------
# All text in Arial. Where Arial is not installed (Linux), the metric-compatible Liberation Sans
# is registered under that name for drawing, and the SVG still names Arial.
if (.Platform$OS.type == "windows") grDevices::windowsFonts(Arial = grDevices::windowsFont("Arial"))
if (requireNamespace("systemfonts", quietly = TRUE) && !any(systemfonts::system_fonts()$family == fig_font)) {
  lib  <- systemfonts::system_fonts() %>% filter(family == "Liberation Sans")
  pick_font <- function(sty) { f <- lib$path[lib$style == sty]; if (length(f)) f[1] else lib$path[1] }
  if (nrow(lib)) systemfonts::register_font(fig_font, plain = pick_font("Regular"), bold = pick_font("Bold"),
                                            italic = pick_font("Italic"), bolditalic = pick_font("Bold Italic"))
}
# svglite styles its shapes through a style sheet inside the file. Word and some other programs
# draw SVG without reading style sheets, so every style is written here as plain attributes on
# the element it applies to, and the style sheet is removed (as in scripts 4 to 8).
plain_svg <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  defaults <- c(fill = "none", stroke = "#000000", "stroke-linecap" = "round", "stroke-linejoin" = "round")
  m  <- gregexpr("<(line|polyline|polygon|path|rect|circle|text)\\b[^>]*>", lines, perl = TRUE)
  el <- regmatches(lines, m)                                      # the elements on each line
  e  <- unlist(el)
  i  <- grepl("\\sstyle='[^']*'", e, perl = TRUE)                 # the clipping rectangles carry no style
  a  <- gsub("\"", "", sub("^.*?\\sstyle='([^']*)'.*$", "\\1", e[i], perl = TRUE), fixed = TRUE)
  a  <- trimws(gsub("\\s*([^:;]+?)\\s*:\\s*([^;]*?)\\s*(;|$)", "\\1='\\2' ", a, perl = TRUE))      # 'key: value;' becomes key='value'
  a  <- sub("font-family='[^']*'", paste0("font-family='", fig_font, "'"), a)
  shape <- !grepl("^<text", e[i])
  for (dflt in names(defaults)) {
    add <- shape & !grepl(paste0("(^| )", dflt, "='"), a)
    a[add] <- paste0(a[add], " ", dflt, "='", defaults[[dflt]], "'")
  }
  bare <- sub("\\s*style='[^']*'", "", e[i], perl = TRUE)
  end  <- regmatches(bare, regexpr("\\s*/?>$", bare, perl = TRUE))
  e[i] <- paste0(substr(bare, 1, nchar(bare) - nchar(end)), " ", a, end)
  regmatches(lines, m) <- relist(e, el)
  s <- paste(lines, collapse = "\n")
  s <- sub("(?s)<defs>\\s*<style\\b.*?</style>\\s*</defs>\\n?", "", s, perl = TRUE)
  ids <- unique(regmatches(s, gregexpr("(?<=<clipPath id=')[^']+", s, perl = TRUE))[[1]])     # plain names for the clipping paths
  for (n in seq_along(ids)) {
    s <- gsub(paste0("id='", ids[n], "'"), paste0("id='clip", n, "'"), s, fixed = TRUE)
    s <- gsub(paste0("url(#", ids[n], ")"), paste0("url(#clip", n, ")"), s, fixed = TRUE)
  }
  stopifnot(!grepl("\\sstyle=", s, perl = TRUE), !grepl("<style", s, fixed = TRUE))
  writeLines(s, file, useBytes = TRUE)
}
save_fig <- function(p, name, w, h, dpi = 200) {
  svg_file <- file.path(outdir, paste0(name, ".svg"))
  ggsave(svg_file, p, device = svglite::svglite, width = w, height = h)
  plain_svg(svg_file)
  ggsave(file.path(outdir, paste0(name, ".png")), p, width = w, height = h, dpi = dpi, bg = "white")
}
base_theme <- theme_minimal(base_size = 9, base_family = fig_font) +
  theme(text = element_text(colour = ink), axis.text = element_text(colour = ink2), panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = hair, linewidth = 0.25), strip.text = element_text(face = "bold", hjust = 0, colour = ink),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), plot.margin = margin(6, 10, 6, 6))
sex_words  <- c("women" = "Women", "men" = "Men")
band_words <- c("0-24" = paste0("Ages 0", dash, "24"), "25-49" = paste0("Ages 25", dash, "49"), "50-74" = paste0("Ages 50", dash, "74"), "75+" = "Ages 75 and over")
y_points <- paste0("Northern excess, % of the South", apos, "s death rate")
y_share  <- paste0("Share of the North", dash, "South gap, %")
signed   <- function(v) sub("-", minus, as.character(v), fixed = TRUE)
rng      <- function(v) gsub("-", dash, v, fixed = TRUE)

# 8a and 8b. The excess in points, divided among causes
# A stack that steps from one period to the next. Causes that add to the excess are stacked above zero and causes
# that narrow it below zero, in the same order.
steps <- function(d) d %>% uncount(2, .id = "edge") %>% mutate(x = mid_year + ifelse(edge == 1, -0.4999, 0.4999))      # each period spans its middle year
stack <- function(d) {                                   # d: row, col, mid_year, cause (bottom of the stack first) and v, the width of its band
  d <- d %>% arrange(row, col, mid_year, cause) %>% group_by(row, col, mid_year) %>%
    mutate(top = cumsum(pmax(v, 0)), base = top - pmax(v, 0), low = cumsum(pmin(v, 0)), roof = low - pmin(v, 0)) %>% ungroup()
  bind_rows(d %>% transmute(row, col, cause, side = "adds", mid_year, ymin = base, ymax = top),
            d %>% transmute(row, col, cause, side = "narrows", mid_year, ymin = low, ymax = roof)) %>%
    group_by(row, col, cause, side) %>% filter(any(ymax > ymin)) %>% ungroup() %>% steps()      # a cause that never narrows the gap has no band below zero
}
band_key <- function(codes) {                            # the words beside each colour
  w <- unname(cause_words[codes]); k <- setNames(w, w)
  k[[cause_words[["ACC"]]]] <- "Accidents, without drug\nor alcohol poisoning"
  if ("OTHER_DEM" %in% codes) k[[cause_words[["OTHER_DEM"]]]] <- "Other causes"
  if ("DEMENTIA" %in% codes) k[[cause_words[["DEMENTIA"]]]] <- paste0("Dementia and\nAlzheimer", apos, "s disease")
  k
}
stacked <- function(d, total, codes) {                   # d: the series named in codes, with row and col; total: all causes, likewise
  st <- stack(d %>% mutate(cause = factor(words, unname(cause_words[codes])), v = points))
  ggplot() + geom_ribbon(data = st, aes(x, ymin = ymin, ymax = ymax, fill = cause, group = interaction(cause, side))) +
    geom_hline(yintercept = 0, colour = ink2, linewidth = 0.3) +
    geom_line(data = steps(total) %>% mutate(what = "All causes"), aes(x, points, linetype = what), colour = ink, linewidth = 0.4) +
    scale_fill_manual(values = setNames(unname(band_cols[codes]), unname(cause_words[codes])), labels = band_key(codes)) +
    scale_linetype_manual(values = c("All causes" = "solid")) + scale_y_continuous(breaks = seq(-10, 60, 10), labels = signed) +
    labs(x = NULL, y = y_points) + base_theme +
    theme(panel.grid.major.x = element_blank(), panel.spacing = unit(0.5, "cm"), legend.key.height = unit(0.4, "cm"), legend.key.width = unit(0.45, "cm"))
}
by_sex <- moving %>% filter(sex %in% names(sex_words), band %in% four_bands) %>% mutate(row = factor(sex_words[sex], sex_words), col = factor(band_words[band], band_words))
one_row <- function(d) d %>% filter(band == "25-49") %>% mutate(col = row, row = 1)      # ages 25-49: women and men side by side
p_25_49 <- stacked(one_row(by_sex %>% filter(code %in% drawn_25_49)), one_row(by_sex %>% filter(code == "ALL")), drawn_25_49) + facet_grid(. ~ col) +
  scale_x_continuous(breaks = seq(1985, 2020, 5), expand = expansion(add = 0.5)) +
  guides(fill = guide_legend(reverse = TRUE, order = 1), linetype = guide_legend(order = 2)) + theme(legend.position = "right", legend.justification = "center")
save_fig(p_25_49, "excess_by_cause_25_49", 7.5, 3.6)
p_bands <- stacked(by_sex %>% filter(code %in% drawn_all), by_sex %>% filter(code == "ALL"), drawn_all) + facet_grid(row ~ col) +
  scale_x_continuous(breaks = seq(1990, 2020, 10), expand = expansion(add = 0.5)) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE, order = 1), linetype = guide_legend(order = 2)) + theme(strip.text.y = element_text(hjust = 0.5))
save_fig(p_bands, "excess_by_cause_age_bands", 7.5, 4.7)

# 8c. Every cause group's share of the gap in 2023-25, with its interval
latest <- longer %>% filter(period == "2023-25", kind == "group")
by_share <- latest %>% filter(sex == "persons", band == "All ages") %>% arrange(share) %>% pull(words)          # largest share of the gap at all ages at the top
d_share <- latest %>% filter(sex %in% names(sex_words), band %in% four_bands) %>%
  mutate(col = factor(band_words[band], band_words), Sex = factor(sex_words[sex], sex_words), y = match(words, by_share) + ifelse(sex == "women", 0.2, -0.2))      # women above men
stopifnot(nrow(d_share) == 18 * 2 * 4, all(d_share$offset <= offset_limit), !anyNA(d_share$share_lo))
p_share <- ggplot(d_share, aes(y = y, colour = Sex)) + geom_vline(xintercept = 0, colour = ink2, linewidth = 0.3) +
  geom_segment(aes(x = share_lo, xend = share_hi, yend = y), linewidth = 0.6, lineend = "round") + geom_point(aes(x = share), size = 1.5) +
  facet_grid(. ~ col, scales = "free_x") + scale_colour_manual(values = sex_cols) +
  scale_y_continuous(breaks = seq_along(by_share), labels = by_share, expand = expansion(add = 0.6)) + scale_x_continuous(labels = signed) +
  labs(x = y_share, y = NULL) + base_theme + theme(panel.grid.major.y = element_line(colour = hair, linewidth = 0.25), panel.spacing = unit(0.45, "cm"), axis.text.y = element_text(colour = ink))
save_fig(p_share, "share_by_cause_group_2023_25", 7.5, 4.6)

# 8d. The northern excess within each cause at ages 25-49, by period, from the Poisson model (the layout of script 4)
panels  <- c(ALL = "All causes", DRUG = "Drug-related", CVD = "Cardiovascular", ALC = "Alcohol-related", SUI = "Suicide",
             CANCER = "Cancer", RESP = "Respiratory", ACC = "Accidents", HIV = "HIV", OTHER_DEM = "Other causes")      # in the order drawn, row by row
periods <- names(long_periods)
d_within <- longer %>% filter(band == "25-49", sex %in% names(sex_words), code %in% names(panels)) %>%
  mutate(panel = factor(panels[code], unname(panels)), Sex = factor(sex_words[sex], sex_words), y = match(period, periods) + ifelse(sex == "women", -0.22, 0.22))      # women above men
stopifnot(nrow(d_within) == length(panels) * length(periods) * 2, !anyNA(d_within[, c("model_excess", "model_lo", "model_hi")]))
x_within <- c(min(0, d_within$model_lo), max(100, d_within$model_hi)) + c(-4.5, 4.5); w_within <- diff(x_within)      # one scale for every panel; estimates and intervals above 100 are drawn in full
# The 2023-25 values are written to the right of their intervals; in a panel where one of them would not fit there, both
# are written to the left (a value and its gap take 16% of the width). None is written beside a wide interval.
v_within <- d_within %>% filter(period == "2023-25") %>% group_by(code) %>% filter(all(model_hi - model_lo <= wide_limit)) %>%
  mutate(left = any(model_hi + 0.16 * w_within > x_within[2])) %>% ungroup() %>%
  mutate(x = ifelse(left, model_lo - 0.03 * w_within, model_hi + 0.03 * w_within), hjust = as.numeric(left), label = signed(sprintf("%.0f%%", model_excess)))
stopifnot(all(ifelse(v_within$left, v_within$model_lo - 0.16 * w_within > 0, v_within$model_hi + 0.16 * w_within < x_within[2])))      # each value fits beside its interval, clear of the zero line
axis_col <- "#C3C2B7"
p_within <- ggplot(d_within, aes(y = y)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 4.5, ymax = 5.5, fill = "#F0EFEA") +                # the pandemic years
  geom_vline(xintercept = 0, colour = axis_col, linewidth = 0.45) +
  geom_segment(aes(x = model_lo, xend = model_hi, yend = y, colour = Sex), linewidth = 0.75, lineend = "round") +
  geom_point(aes(x = model_excess, fill = Sex), shape = 21, colour = "#FFFFFF", size = 2.4, stroke = 0.55) +
  geom_text(data = v_within, aes(x = x, label = label, hjust = hjust), size = 7.6 / .pt, colour = ink, family = fig_font) +
  facet_wrap(~ panel, ncol = 5, scales = "free_x") +
  scale_x_continuous(limits = x_within, expand = c(0, 0), breaks = seq(-50, 100, 50), labels = signed) +
  scale_y_reverse(breaks = seq_along(periods), labels = rng(periods), limits = c(6.62, 0.38), expand = c(0, 0)) +
  scale_colour_manual(values = sex_cols, name = NULL) + scale_fill_manual(values = sex_cols, name = NULL) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 1)) +
  labs(x = paste0("Northern excess: percentage by which the death rate in the North exceeds the South", apos, "s"), y = NULL) +
  theme_minimal(base_size = 9, base_family = fig_font) +
  theme(plot.background = element_rect(fill = "#FFFFFF", colour = NA),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(colour = hair, linewidth = 0.3),
        axis.line.x = element_line(colour = axis_col, linewidth = 0.4), axis.ticks = element_blank(),
        axis.text.x = element_text(colour = ink2, size = 8, margin = margin(t = 3)), axis.text.y = element_text(colour = ink, size = 8.3, margin = margin(r = 5)),
        axis.title.x = element_text(colour = ink2, size = 9, margin = margin(t = 9)),
        strip.text = element_text(face = "bold", hjust = 0, size = 9, colour = ink, margin = margin(b = 4.5)),
        panel.spacing.x = unit(11, "pt"), panel.spacing.y = unit(15, "pt"),
        legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(0, 0, 2, 0), legend.box.spacing = unit(6, "pt"),
        legend.text = element_text(size = 9, colour = ink), legend.key.width = unit(22, "pt"), legend.key.height = unit(11, "pt"), plot.margin = margin(4, 10, 4, 4))
save_fig(p_within, "excess_within_cause_25_49_by_period", 7.5, 4.9, dpi = 300)      # the resolution of script 4

# ---- 9. captions, as text ---------------------------------------------------------------------------------
# Where the remaining other causes lie under 25, in every moving period: how many of the deaths of each sex, and how much of the gap
# for both sexes together, are in the first year of life
young <- bands[["0-24"]]; o <- match(sets$OTHER, names(groups))
infancy <- t(vapply(mids, function(mid) {
  yi <- match((mid - half):(mid + half), years)
  d <- apply(D[, , young, o, yi], 1:3, sum); p <- apply(P[, , young, yi], 1:3, sum)                 # area x sex x age group
  both <- d["North", , ] + d["South", , ]                                                            # sex x age group
  gap <- esp[young] * (colSums(d["North", , ]) / colSums(p["North", , ]) - colSums(d["South", , ]) / colSums(p["South", , ]))
  c(deaths_men = both["M", 1] / sum(both["M", ]), deaths_women = both["F", 1] / sum(both["F", ]), gap = gap[[1]] / sum(gap))
}, numeric(3)))
stopifnot(all(infancy > 0.5))                            # the caption says 'most'
stack_note  <- paste0("The percentage by which the directly age-standardised death rate in the North exceeds that in the South (including London), divided among causes of death: ",
                      "each band is the gap in death rates from that cause as a percentage of the South", apos, "s death rate from all causes. ",
                      "The line is the excess from all causes; a cause with a lower rate in the North is drawn below zero. Three-year moving periods, each drawn at its middle year.")
causes_note <- paste("Each death is counted in one cause group: accidental poisoning by drugs or alcohol with drug-related or alcohol-related deaths,",
                     "and poisoning that is intentional or of undetermined intent with suicide.")
other_note  <- function(with_dementia) paste0("Other causes are diabetes, digestive disease, ", if (with_dementia) "dementia, " else "",
                                              "other mental, behavioural and neurological conditions, genitourinary disease, ill-defined causes, other external causes, COVID-19 and all other causes.")
coding_note <- paste("Causes are coded to ICD-9 to 2000 and to ICD-10 from 2001, and ONS changed its coding of the underlying cause in 1984, 1993, 2011 and 2014:",
                     "these changes moved deaths between groups, most of all between respiratory disease, dementia and cardiovascular disease at older ages.")
src <- "Sources: ONS death registrations, extract of December 2026; ONS mid-year population estimates."
captions <- c(
  paste0("The northern excess in death rates at ages 25", dash, "49 and the causes that make it up, by sex, 1981", dash, "2025"),
  paste(stack_note, causes_note, other_note(TRUE), "The 95% intervals are in excess_by_cause_group_moving.csv.", src),
  "",
  paste0("The northern excess in death rates and the causes that make it up, by age band and sex, 1981", dash, "2025"),
  paste(stack_note, causes_note, other_note(FALSE), "Under 25, most of these deaths, and most of the gap from them for both sexes together, are in the first year of life.", coding_note, "The 95% intervals are in excess_by_cause_group_moving.csv.", src),
  "",
  paste0("Share of the North", dash, "South gap in death rates from each cause group, by age band and sex, 2023", dash, "25"),
  paste0("Each of the 18 cause groups as a percentage of the gap between North and South (including London) in the directly age-standardised death rate from all causes, ",
         "with 95% intervals from 10,000 simulated sets of deaths. The shares for each sex add up to 100 in each panel; a cause with a lower rate in the North has a negative share. ",
         "Scales differ between panels. Causes are in order of their share of the gap at all ages for both sexes together. The numbers are in excess_by_cause_group_periods.csv. ", src),
  "",
  paste0("Northern excess in death rates at ages 25", dash, "49 within each cause group, by sex and period, 1981", dash, "2025"),
  paste0("Percentage by which the death rate in the North exceeds that in the South (including London), from Poisson models of deaths on area and five-year age group. ",
         "Lines are 95% confidence intervals and shading marks the pandemic years. The numbers are for 2023", dash, "25 and are not written where an interval is wider than ", wide_limit, " percentage points. ",
         paste(causes_note, other_note(TRUE), "The numbers are in excess_by_cause_group_periods.csv.", src)))
writeLines(enc2utf8(captions), file.path(outdir, "cause_groups_captions.txt"), useBytes = TRUE)

# ---- 10. summary --------------------------------------------------------------------------------------------
width_before <- options(width = 220)                     # wide tables on one line
cat("\nThe northern excess on cause groups that count each death once, written to", normalizePath(outdir), "\n")
cat("\nThe extract: ", format(sum(A), big.mark = ","), " deaths, 1981-2025; the 18 cause groups add up to all causes in every one of the ", format(nrow(sums), big.mark = ","), " cells\n", sep = "")
cat("\nThe extract against the other sources (deaths in each, cells that differ, largest difference in a cell)\n")
print(as.data.frame(checks %>% transmute(check = substr(check, 1, 1), cause = substr(cause, 1, 58), expect, cells, extract = deaths_extract, other = deaths_other, cells_differing, largest = largest_cell_difference)), row.names = FALSE)
cat(sprintf("\nNorthern excess from standardised rates against the Poisson model of the 2026 paper: they differ by %.1f percentage points at most (%.1f on average)\n", model_gap$largest, model_gap$mean))
cat("Poisson models not fitted because one area had no deaths:", unfitted, "\n")
cat("\nWith the person-years of the North, of the South or of both as age weights, in place of the European Standard Population (men and women, every moving period):\n",
    "the largest and the mean change in the northern excess from all causes, the largest change in the points of any band drawn, and the largest change in\n",
    "any such band's share of the gap in 2023-25 (percentage points)\n", sep = "")
print(as.data.frame(drift %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
unstable <- moving %>% filter(code == "ALL", sex != "persons", band %in% four_bands, offset > offset_limit) %>% group_by(sex, band) %>%
  summarise(periods = n(), from = period[which.min(mid_year)], to = period[which.max(mid_year)], .groups = "drop")
cat("Periods in which cause groups that narrow the gap offset more than ", offset_limit, "% of it, by sex and age band:\n", sep = "")
print(as.data.frame(unstable %>% mutate(ages = band_label(band)) %>% select(sex, ages, periods, from, to)), row.names = FALSE)
cat(sprintf("Under 25, in every moving period, the first year of life holds at least %.0f%% of the deaths of each sex from the remaining other causes and at least %.0f%% of the gap from them for both sexes together\n",
            100 * min(infancy[, 1:2]), 100 * min(infancy[, "gap"])))
if (!is.null(versus8)) {
  cat("\nAgainst script 8 (2017 extract and NOMIS), the eight groups of the 2018 paper: largest difference in points of the northern excess, by age band\n")
  print(as.data.frame(versus8 %>% filter(!is.na(points8), note == "") %>% group_by(ages = band_label(band), cause) %>% summarise(largest = max(abs(points - points8)), .groups = "drop") %>%
                        pivot_wider(names_from = ages, values_from = largest) %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
}
m2549 <- moving %>% filter(sex == "men", band == "25-49", code %in% c("ALL", "NOT_HIV", "HIV"))
most  <- with(filter(m2549, code == "HIV"), period[which.min(points)])                       # the period in which HIV took most from the excess
hiv <- m2549 %>% filter(period %in% c(most, "2023-25")) %>% arrange(mid_year, match(code, c("ALL", "NOT_HIV", "HIV"))) %>%
  transmute(period, cause = words, excess_within_pct = sprintf("%.1f (%.1f to %.1f)", 100 * (ratio - 1), 100 * (ratio_lo - 1), 100 * (ratio_hi - 1)), points_of_the_excess = sprintf("%.1f (%.1f to %.1f)", points, points_lo, points_hi))
cat("\nMen aged 25-49, in the period in which HIV took most from the northern excess and in 2023-25: the excess from all causes, from all causes other than HIV and from HIV\n",
    "(% by which the North's standardised rate exceeds the South's; points of the excess from all causes)\n", sep = "")
print(as.data.frame(hiv), row.names = FALSE)
show <- function(b, s) longer %>% filter(band == b, period == "2023-25", sex == s) %>% mutate(cause = factor(words, cause_order)) %>% arrange(cause) %>%
  transmute(cause, gap = sprintf("%.2f", gap), points = sprintf("%.1f (%.1f to %.1f)", points, points_lo, points_hi), share = ifelse(is.na(share_lo), "", sprintf("%.1f (%.1f to %.1f)", share, share_lo, share_hi)),
            model_excess = ifelse(is.na(model_excess), "", sprintf("%.1f (%.1f to %.1f)", model_excess, model_lo, model_hi)))
for (b in names(bands)) for (s in c("men", "women", "persons")) {
  cat("\nAges ", band_label(b), ", ", s, ", 2023-25: gap per 100,000, points of the northern excess, share of the gap (%) and excess within the cause from the Poisson model (%), with 95% intervals\n", sep = "")
  print(as.data.frame(show(b, s)), row.names = FALSE)
}
options(width_before)
