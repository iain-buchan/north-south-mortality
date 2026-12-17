# =====================================================================
# North-South divide in English mortality by cause of death, 1981-2025
# Script 18 of 19: the nine regions - which parts of the North make up the northern excess, and through which causes
#
# Iain Buchan, 16 Dec 2026. Exploratory work in progress; not peer reviewed.
#
# Why
#   Scripts 1 to 17 compare the North, five regions taken together, with the South. They do not show
#   whether the excess is spread evenly over the North or concentrated in some of it, nor whether
#   each region reaches its excess through the same causes. In December 2026 ONS tabulated the deaths
#   of the December extract by the nine regions of England. This script repeats the main analysis,
#   that of script 10, with each northern region in place of the North.
#
# Areas
#   North   North East, North West, Yorkshire and The Humber, East Midlands, West Midlands
#   South   East of England, South East, South West, London
#   Each northern region is compared with the South as a whole, as the North is in the papers. So are
#   two parts of the North: its three northernmost regions (North East, North West, Yorkshire and
#   The Humber) and the Midlands (East and West Midlands). The four southern regions are parts of
#   the comparator, so for them the script gives death rates only.
#
# What it does (men, women and persons; the 18 cause groups of script 10 and the groups taken together)
#   1  Reads the deaths by region and checks them: summed to North, South and London they must equal
#      the December extract in every cause, sex, age group and year. Reads the populations by region
#      and checks them in the same way against the population file of the other scripts.
#   2  For each of the eight areas compared with the South (five regions, two parts of the North, and
#      the North itself as a check) and each of the six longer periods of script 10, repeats steps 4
#      to 6 of script 10 with the same code and the same random numbers: standardised rates, the gap
#      in points and as a share, with intervals from 10,000 simulated sets of deaths, and the excess
#      from the Poisson model of the 2026 paper. For the North the results must equal script 10's.
#   3  For three-year moving periods, 1981-83 to 2023-25, gives the same rates, points and shares
#      without intervals, at ages 25-49, under 75 and all ages, and the Poisson model for all causes
#      and six other series. With the same model, compares the North without each of its regions in
#      turn with the South, in the six longer periods: how far the northern excess rests on one region.
#   4  Excess deaths, as script 11: the deaths in the area minus those expected at the South's rates in
#      each age group and sex, with a 95% interval from Poisson variances. This measure adds up across
#      regions as well as across causes, so each region's share of the North's excess deaths is given
#      beside its share of the North's person-years.
#   5  Standardised death rates for all nine regions, the two parts of the North, the North and the South.
#   6  Three figures at ages 25-49: the excess of each northern region over the South by three-year
#      period; the excess of each northern region in 2023-25 divided among nine cause bands, for
#      women and men; and death rates from all causes in each of the nine regions.
#   Deaths are counted by year of registration. Script 17 shows what registration delays do to the
#   comparison of North and South; the table by year of occurrence does not divide the regions.
#
# Checks made when the script runs
#   The workbook: its shape, and the 18 groups against all causes in every cell.
#   Deaths by region against the December extract, and populations by region against the population
#   file of the other scripts, in every cell.
#   For the North, every number equals that of script 10 (the six longer periods), where its table is
#   present, and the excess deaths equal those of script 11, where its table is present.
#   The points add up to the excess and the shares to 100. Excess deaths add up across the 18 cause
#   groups to those from all causes, and across the five regions to those of the North.
#   The deaths of the North with a region left out, and those of that region, are together the North's.
#
# Data (in ./data)
#   deathsregionsandoccurrence1981to2025.xlsx          further ONS tables of December 2026; sheet '1_Regions'
#   deathsnorthsouthlondon1981to2025causegroups.xlsx   ONS extract of December 2026, for the check
#                                                      (both saved without a password)
#   nomis_pop_regions_1981_2025.csv                    ONS mid-year population estimates by region
#   nomis_pop_nsl_1981_2025.csv                        the same summed to North, South and London, for the check
#
# Outputs (written to ./output/regions)
#   by_region_periods.csv        every measure for the eight areas compared with the South, the six longer periods
#   by_region_moving.csv         step 3: three-year moving periods
#   north_without_each_region.csv      step 3: the North with one region left out, against the South, beside the whole North
#   rates_by_region.csv          step 5: standardised rates for every area, the longer and the moving periods
#   excess_by_region_25_49, excess_by_cause_and_region_2023_25, death_rates_by_region_25_49      each as .svg and .png
#   regions_captions.txt         the captions, as text
#   The figures carry no title or caption, so that captions can be set as text beside them.
#
# Needs: readxl, dplyr (1.1.0 or later), tidyr, readr, ggplot2 (3.4.0 or later), svglite (installed automatically if absent).
# About seven minutes.
# =====================================================================

pkgs <- c("readxl", "dplyr", "tidyr", "readr", "ggplot2", "svglite")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
stopifnot(packageVersion("ggplot2") >= "3.4.0", packageVersion("dplyr") >= "1.1.0")
if (!isTRUE(l10n_info()[["UTF-8"]]))                     # the minus signs and dashes in the labels need a UTF-8 locale
  for (loc in c("en_GB.UTF-8", "C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break

# ---- configuration ---------------------------------------------------
reg_file    <- file.path("data", "deathsregionsandoccurrence1981to2025.xlsx")
ext_file    <- file.path("data", "deathsnorthsouthlondon1981to2025causegroups.xlsx")
pop_file    <- file.path("data", "nomis_pop_regions_1981_2025.csv")
pop3_file   <- file.path("data", "nomis_pop_nsl_1981_2025.csv")
in_script10 <- file.path("output", "cause_groups", "excess_by_cause_group_periods.csv")               # compared if present
in_script11 <- file.path("output", "cause_groups_rates", "rate_ratios_and_excess_deaths.csv")        # compared if present
outdir      <- file.path("output", "regions")
fig_font    <- "Arial"
years <- 1981:2025
half  <- 1                                               # years either side of the middle year: three-year moving periods
mids  <- 1982:2024
long_periods <- list("1981-90" = 1981:1990, "1991-2000" = 1991:2000, "2001-10" = 2001:2010,
                     "2011-19" = 2011:2019, "2020-22" = 2020:2022, "2023-25" = 2023:2025)
ages  <- c("<1", "01-04", "05-09", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49",
           "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85+")
esp   <- c(1000, 4000, 5500, 5500, 5500, 6000, 6000, 6500, 7000, 7000, 7000, 7000, 6500, 6000, 5500, 5000, 4000, 2500, 2500)      # 2013 European Standard Population
bands <- list("0-24" = 1:6, "25-49" = 7:11, "50-74" = 12:16, "75+" = 17:19, "<75" = 1:16, "All ages" = 1:19,
              "25-44" = 7:10, "1-24" = 2:6)              # as script 10
moving_bands <- c("25-49", "<75", "All ages")            # the age bands of the moving periods and of the table of rates
minus <- intToUtf8(8722); dash <- intToUtf8(8211); apos <- intToUtf8(8217)

groups <- c(                                             # code = the label in the workbooks (as script 10)
  CVD = "Cardiovascular", DIAB = "Diabetes", BREAST = "Breast cancer", CANCER_OTH = "Other cancers", RESP = "Respiratory",
  DEMENTIA = "Dementia and Alzheimers disease", DIGEST = "Digestive", MENT_NEURO = "Other mental behavioural and neurological",
  GU = "Genitourinary", ILLDEF = "Symptoms signs and ill-defined causes", COVID = "COVID-19", HIV = "HIV",
  EXT_OTH = "Other external causes", REST = "All other causes", ALC = "Alcohol-related", DRUG = "Drug-related", SUI = "Suicide", ACC = "Accidents")
sets <- list(                                            # groups taken together (as script 10)
  CANCER    = c("BREAST", "CANCER_OTH"),
  OTHER     = c("DIAB", "DIGEST", "MENT_NEURO", "GU", "ILLDEF", "COVID", "EXT_OTH", "REST"),
  OTHER_DEM = c("DIAB", "DIGEST", "MENT_NEURO", "GU", "ILLDEF", "COVID", "EXT_OTH", "REST", "DEMENTIA"),
  OTHER2018 = c("RESP", "DEMENTIA", "DIGEST", "MENT_NEURO", "GU", "ILLDEF", "COVID", "HIV", "EXT_OTH", "REST"),
  DAS       = c("DRUG", "ALC", "SUI"),
  NOT_HIV   = setdiff(names(groups), "HIV"))
series <- c(as.list(setNames(names(groups), names(groups))), sets)
series_all <- c(list(ALL = names(groups)), series)
kind_of <- c(ALL = "all", setNames(rep("group", length(groups)), names(groups)), setNames(rep("groups together", length(sets)), names(sets)))
cause_words <- c(groups, CANCER = "Cancer", OTHER = "Other causes", OTHER_DEM = "Other causes with dementia", OTHER2018 = "Causes not named in the 2018 paper",
                 DAS = "Drug-related, alcohol-related and suicide together", NOT_HIV = "All causes other than HIV", ALL = "All causes")
cause_words[c("DEMENTIA", "MENT_NEURO", "ILLDEF")] <- c(paste0("Dementia and Alzheimer", apos, "s disease"), "Other mental, behavioural and neurological",
                                                         "Symptoms, signs and ill-defined causes")
drawn_25_49 <- c("CVD", "RESP", "CANCER", "OTHER_DEM", "HIV", "ALC", "DRUG", "SUI", "ACC")             # the nine bands that script 10 draws at ages 25-49, bottom of the stack first
stopifnot(setequal(unlist(series[drawn_25_49]), names(groups)), !anyDuplicated(unlist(series[drawn_25_49])))
model_series <- c("ALL", "DRUG", "ALC", "SUI", "ACC", "CVD", "DAS")      # the series of the Poisson model in the moving periods
rate_series  <- c("ALL", drawn_25_49, "DAS")                            # the series of the table of rates
band_cols <- c(CVD = "#6250D6", RESP = "#EB6834", CANCER = "#1BAF7A", OTHER_DEM = "#CFCEC6", HIV = "#6F6E69",
               ALC = "#EDA100", DRUG = "#E87BA4", SUI = "#008300", ACC = "#2A78D6")      # as script 10
sex_cols <- c(Women = "#2A78D6", Men = "#EB6834")

north_regions <- c("North East", "North West", "Yorkshire and The Humber", "East Midlands", "West Midlands")
south_regions <- c("East of England", "South East", "South West", "London")
regions <- c(north_regions, south_regions)
compared <- c(as.list(setNames(north_regions, north_regions)),      # the areas compared with the South
              list("Three northernmost regions" = north_regions[1:3], "Midlands" = north_regions[4:5], "North" = north_regions))
all_areas <- c(compared, as.list(setNames(south_regions, south_regions)), list("South" = south_regions))      # every area that has a death rate
three <- list(North = north_regions, South = south_regions[1:3], London = "London")      # as in the December extract, where 'South' means the South excluding London
n_sim <- 10000
seed  <- 20261202                                        # the seed of script 10, so that the results for the North are its results
ink <- "#0B0B0B"; ink2 <- "#52514E"; hair <- "#E1E0D9"; shade <- "#F0EFEC"; ref_col <- "#C3C2B7"
north_col <- "#EB6834"; south_col <- "#2A78D6"; london_col <- "#1BAF7A"      # the colours of the areas in script 15

for (f in c(reg_file, ext_file, pop_file, pop3_file))
  if (!file.exists(f)) stop("Cannot find '", f, "' from ", getwd(), " - setwd() to the '2026 Causes' folder.")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
span <- function(from, to) ifelse(from %/% 100 == to %/% 100, sprintf("%d-%02d", from, to %% 100), sprintf("%d-%d", from, to))      # 2023-25, 1999-2001
z975 <- qnorm(0.975)
moving <- setNames(lapply(mids, function(m) (m - half):(m + half)), span(mids - half, mids + half))

# ---- 1. deaths and populations by region, and their checks -------------------------------------------
read_deaths <- function(file, sheet, area_col, area_names) {
  raw <- read_excel(file, sheet = sheet)
  stopifnot(identical(names(raw), c("Cause", area_col, "Sex", "Agegroup", as.character(years))))
  raw <- raw %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "deaths") %>%
    transmute(cause = Cause, area = .data[[area_col]], sex = unname(c(Male = "M", Female = "F")[Sex]), age = Agegroup, year = as.integer(year), deaths = as.numeric(deaths))
  stopifnot(nrow(raw) == 754 * length(area_names) * 45, !anyNA(raw), all(raw$age %in% ages), setequal(raw$area, area_names),
            setequal(raw$cause, c("All causes", "Obesity", groups)), all(raw$deaths >= 0), all(raw$deaths == round(raw$deaths)),
            !any(duplicated(raw[, c("cause", "area", "sex", "age", "year")])))
  x <- expand_grid(cause = c("All causes", unname(groups)), area = area_names, sex = c("M", "F"), age = ages, year = years) %>%
    left_join(raw, by = c("cause", "area", "sex", "age", "year"))
  absent <- filter(x, is.na(deaths))                     # the only cells absent are suicides below age 10, which ONS does not produce: set to zero
  stopifnot(all(absent$cause == "Suicide"), setequal(absent$age, ages[1:3]), nrow(absent) == length(area_names) * 2 * 3 * length(years))
  x$deaths[is.na(x$deaths)] <- 0
  x$code <- ifelse(x$cause == "All causes", "ALL", names(groups)[match(x$cause, groups)])
  dn <- list(area = area_names, sex = c("M", "F"), age = ages, cause = names(groups), year = as.character(years))
  D <- array(0, lengths(dn), dn); A <- array(0, lengths(dn[-4]), dn[-4])
  g <- x[x$code != "ALL", ]; a <- x[x$code == "ALL", ]
  D[cbind(match(g$area, area_names), match(g$sex, dn$sex), match(g$age, ages), match(g$code, names(groups)), match(g$year, years))] <- g$deaths
  A[cbind(match(a$area, area_names), match(a$sex, dn$sex), match(a$age, ages), match(a$year, years))] <- a$deaths
  stopifnot(all(apply(D, c(1, 2, 3, 5), sum) == A))      # the 18 groups add up to all causes in every cell, so each death is counted once
  D
}
D9 <- read_deaths(reg_file, "1_Regions", "Region", regions)                                   # deaths by region, sex, age group, cause group and year
D3 <- read_deaths(ext_file, "Data", "RegionGroup", names(three))                              # the December extract
together <- function(X, parts) apply(X[parts, , , , , drop = FALSE], 2:5, sum)                # deaths in several regions taken together
for (a in names(three)) stopifnot(all(together(D9, three[[a]]) == D3[a, , , , ]))             # the regions add up to the December extract in every cell
pop <- read_csv(pop_file, show_col_types = FALSE)
stopifnot(identical(names(pop), c("code", "region", "sex", "age", as.character(years))), nrow(pop) == 9 * 2 * 19, !anyNA(pop), setequal(pop$region, regions),
          all(pop$age %in% 1:19), !any(duplicated(pop[, c("region", "sex", "age")])))
pop <- pop %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "pop") %>% mutate(year = as.integer(year))
dp <- list(area = regions, sex = c("M", "F"), age = ages, year = as.character(years))
P9 <- array(0, lengths(dp), dp)
P9[cbind(match(pop$region, regions), match(pop$sex, dp$sex), pop$age, match(pop$year, years))] <- pop$pop
pop3 <- read_csv(pop3_file, show_col_types = FALSE) %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "pop") %>% mutate(year = as.integer(year))
P3 <- array(0, c(3, 2, 19, length(years)), list(names(three), c("M", "F"), ages, as.character(years)))
P3[cbind(match(pop3$area, names(three)), match(pop3$sex, c("M", "F")), pop3$age, match(pop3$year, years))] <- pop3$pop
ptogether <- function(parts) apply(P9[parts, , , , drop = FALSE], 2:4, sum)
stopifnot(all(P9 > 0), nrow(pop3) == 3 * 2 * 19 * length(years))
for (a in names(three)) stopifnot(all(ptogether(three[[a]]) == P3[a, , , ]))                  # the populations add up to those of the other scripts in every cell

# deaths and populations of every area, and of the South
DA <- lapply(all_areas, function(parts) together(D9, parts)); PA <- lapply(all_areas, ptogether)
pair <- function(a, dA = DA[[a]], pA = PA[[a]]) {        # an area as 'North' beside the South, in the layout of script 10's arrays
  dn2 <- list(area = c("North", "South"), sex = c("M", "F"), age = ages, cause = names(groups), year = as.character(years))
  D <- array(0, lengths(dn2), dn2); P <- array(0, lengths(dn2[-4]), dn2[-4])
  D["North", , , , ] <- dA; D["South", , , , ] <- DA[["South"]]; P["North", , , ] <- pA; P["South", , , ] <- PA[["South"]]
  list(D = D, P = P)
}

# ---- 2. the analysis of script 10, with each area in place of the North: the six longer periods -----------
# The functions below are those of script 10, with the deaths and populations passed in.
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
  X <- model.matrix(m); k <- ncol(X); b <- coef(m); off <- log(x$pop)                            # three further steps of the iteration, as in script 10
  for (i in 1:3) { eta <- drop(X %*% b); mu <- exp(eta + off); wf <- lm.wfit(X, eta + (x$deaths - mu) / mu, mu); b <- wf$coefficients }
  stopifnot(wf$rank == k, all(wf$qr$pivot == seq_len(k)))
  j <- match("north", colnames(X)); se <- sqrt(chol2inv(wf$qr$qr[seq_len(k), seq_len(k), drop = FALSE])[j, j]); b <- b[[j]]
  100 * (exp(c(b, b - z975 * se, b + z975 * se)) - 1)
}
sexes_in <- list(men = "M", women = "F", persons = c("M", "F"))
analyse <- function(D, P2, yrs, period, mid_year, model_for) {   # D, P2: deaths and populations with the area as 'North' beside the South
  yi <- match(yrs, years); stopifnot(!anyNA(yi))
  d <- apply(D[, , , , yi, drop = FALSE], 1:4, sum)      # deaths by area, sex, age group and cause, pooled over the period
  p <- apply(P2[, , , yi, drop = FALSE], 1:3, sum)       # person-years by area, sex and age group
  sim <- lapply(c(M = "M", F = "F"), function(s) {       # its own random numbers for each period and sex
    set.seed(seed + 1000 * yrs[1] + 10 * length(yrs) + (s == "M"))
    list(North = draw(d["North", s, , ]), South = draw(d["South", s, , ])) })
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
      mN <- vapply(seq_len(n_cause), function(j) as.vector(sN[, cols(j), drop = FALSE] %*% kN), numeric(n_sim))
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
longer <- lapply(setNames(names(compared), names(compared)), function(a) { x <- pair(a)
  finish(bind_rows(lapply(names(long_periods), function(p) analyse(x$D, x$P, long_periods[[p]], p, NA, c(names(series), "ALL"))))) })

# ---- 3. three-year moving periods: rates, points and shares without intervals, and the Poisson model -----
quick <- function(D, P2, yrs, period, mid_year) {
  yi <- match(yrs, years); d <- apply(D[, , , , yi, drop = FALSE], 1:4, sum); p <- apply(P2[, , , yi, drop = FALSE], 1:3, sum)
  bind_rows(lapply(names(sexes_in), function(sx) {
    ss <- sexes_in[[sx]]
    dd <- if (length(ss) == 1) d[, ss, , ] else d[, "M", , ] + d[, "F", , ]
    pp <- if (length(ss) == 1) p[, ss, ] else p[, "M", ] + p[, "F", ]
    bind_rows(lapply(moving_bands, function(b) {
      idx <- bands[[b]]; k <- 1e5 * esp[idx] / sum(esp[idx])
      rN <- as.vector((k / pp["North", idx]) %*% dd["North", idx, ]); rS <- as.vector((k / pp["South", idx]) %*% dd["South", idx, ])
      south <- sum(rS); whole <- sum(rN) - sum(rS)
      bind_rows(lapply(names(series_all), function(code) {
        j <- match(series_all[[code]], names(groups)); n <- sum(rN[j]); s <- sum(rS[j])
        mod <- if (code %in% model_series) model_excess(lapply(setNames(ss, ss), function(s) apply(d[, s, , j, drop = FALSE], c(1, 3), sum)), lapply(setNames(ss, ss), function(s) p[, s, ]), idx) else c(NA, NA, NA)
        data.frame(code, kind = unname(kind_of[code]), deaths_north = sum(dd["North", idx, j]), deaths_south = sum(dd["South", idx, j]), rate_north = n, rate_south = s,
                   points = 100 * (n - s) / south, share = if (code == "ALL") 100 else 100 * (n - s) / whole, model_excess = mod[1], model_lo = mod[2], model_hi = mod[3])
      })) %>% mutate(sex = sx, band = b)
    }))
  })) %>% mutate(period = period, mid_year = mid_year)
}
by_moving <- lapply(setNames(names(compared), names(compared)), function(a) { x <- pair(a)
  bind_rows(lapply(mids, function(mid) quick(x$D, x$P, (mid - half):(mid + half), span(mid - half, mid + half), mid))) %>% mutate(words = unname(cause_words[code])) })
# The North without each of its regions in turn, against the South, in the six longer periods: how far the excess of the North rests on any one region
without <- bind_rows(lapply(north_regions, function(r) { rest <- setdiff(north_regions, r); x <- pair(NULL, together(D9, rest), ptogether(rest))
  bind_rows(lapply(names(long_periods), function(p) quick(x$D, x$P, long_periods[[p]], p, NA))) %>% filter(code %in% model_series) %>% mutate(left_out = r, words = unname(cause_words[code])) }))

# ---- 4. excess deaths: observed minus expected at the South's rates in each age group and sex (as script 11) -----
excess_deaths <- function(a, yrs, band_names) {
  yi <- match(yrs, years)
  dA <- apply(DA[[a]][, , , yi, drop = FALSE], 1:3, sum); dB <- apply(DA[["South"]][, , , yi, drop = FALSE], 1:3, sum)      # sex x age group x cause group
  pA <- apply(PA[[a]][, , yi, drop = FALSE], 1:2, sum);   pB <- apply(PA[["South"]][, , yi, drop = FALSE], 1:2, sum)        # person-years, sex x age group
  bind_rows(lapply(names(series_all), function(code) {
    j <- series_all[[code]]
    sA <- apply(dA[, , j, drop = FALSE], 1:2, sum); sB <- apply(dB[, , j, drop = FALSE], 1:2, sum)
    expd <- pA * sB / pB                                 # expected in the area at the South's rates
    vr   <- sA + (pA / pB)^2 * sB                        # Poisson variance of observed minus expected
    bind_rows(lapply(names(sexes_in), function(sx) { s <- sexes_in[[sx]]
      data.frame(code, sex = sx, band = band_names, observed = vapply(bands[band_names], function(idx) sum(sA[s, idx]), numeric(1)),
                 expected = vapply(bands[band_names], function(idx) sum(expd[s, idx]), numeric(1)), excess_var = vapply(bands[band_names], function(idx) sum(vr[s, idx]), numeric(1)),
                 person_years = vapply(bands[band_names], function(idx) sum(pA[s, idx]), numeric(1)), row.names = NULL)
    }))
  }))
}
with_excess <- function(tables, windows, band_names) lapply(setNames(names(tables), names(tables)), function(a) {
  e <- bind_rows(lapply(names(windows), function(p) excess_deaths(a, windows[[p]], band_names) %>% mutate(period = p))) %>%
    mutate(excess = observed - expected, excess_lo = excess - z975 * sqrt(excess_var), excess_hi = excess + z975 * sqrt(excess_var))
  r <- left_join(tables[[a]], e, by = c("code", "sex", "band", "period"))
  stopifnot(nrow(r) == nrow(tables[[a]]), !anyNA(r$excess), all(r$observed == r$deaths_north))
  r %>% mutate(area = a)
})
of_north <- function(l) {                                # each area beside the North: its share of the North's excess deaths and of its person-years
  n <- l[["North"]] %>% transmute(code, sex, band, period, excess_n = excess, py_n = person_years)
  bind_rows(l) %>% left_join(n, by = c("code", "sex", "band", "period")) %>%
    mutate(pct_of_north_excess = ifelse(excess_n > 0, 100 * excess / excess_n, NA), pct_of_north_py = 100 * person_years / py_n)
}
longer_l <- with_excess(longer, long_periods, names(bands)); moving_l <- with_excess(by_moving, moving, moving_bands)
by_long <- of_north(longer_l); by_move <- of_north(moving_l)

# ---- checks ---------------------------------------------------------------------------------------------------
n_series <- length(series_all)
stopifnot(nrow(by_long) == length(compared) * length(long_periods) * 3 * length(bands) * n_series,
          nrow(by_move) == length(compared) * length(mids) * 3 * length(moving_bands) * n_series,
          !anyNA(by_long[, c("gap", "points", "points_lo", "points_hi", "share", "excess")]), !anyNA(by_move[, c("points", "share", "excess")]),
          !anyNA(by_move$model_excess[by_move$code == "ALL"]))
for (r in list(by_long, by_move)) {
  s <- r %>% group_by(area, sex, band, period) %>%
    summarise(p = sum(points[kind == "group"]) - points[code == "ALL"], s = sum(share[kind == "group"]) - 100, e = sum(excess[kind == "group"]) - excess[code == "ALL"],
              p9 = sum(points[code %in% drawn_25_49]) - points[code == "ALL"], .groups = "drop")
  stopifnot(max(abs(c(s$p, s$s, s$p9))) < 1e-8, max(abs(s$e)) < 1e-6)      # points, shares and excess deaths add up across the cause groups
  e5 <- r %>% group_by(code, sex, band, period) %>% summarise(d = sum(excess[area %in% north_regions]) - excess[area == "North"],
                                                              d2 = excess[area == "Three northernmost regions"] + excess[area == "Midlands"] - excess[area == "North"], .groups = "drop")
  stopifnot(max(abs(c(e5$d, e5$d2))) < 1e-6)             # excess deaths add up across the five regions to those of the North
}
# the North without each region: the deaths left in and the deaths of the region left out are together the deaths of the North
left <- without %>% left_join(by_long %>% filter(area == "North") %>% transmute(code, sex, band, period, d_north = deaths_north, north_excess = model_excess, north_lo = model_lo, north_hi = model_hi),
                              by = c("code", "sex", "band", "period")) %>%
  left_join(by_long %>% transmute(left_out = area, code, sex, band, period, d_region = deaths_north), by = c("left_out", "code", "sex", "band", "period"))
stopifnot(nrow(left) == length(north_regions) * length(long_periods) * 3 * length(moving_bands) * length(model_series), nrow(left) == nrow(without), !anyNA(left$model_excess),
          all(left$deaths_north + left$d_region == left$d_north))
fx <- function(v, d) ifelse(is.na(v), NA_character_, formatC(round(v, d) + 0, format = "f", digits = d))      # numbers for the files, as text with fixed decimals: no 1e-04 and no -0
band_label <- function(b) ifelse(b == "75+", "75 and over", ifelse(b == "<75", "under 75", ifelse(b == "All ages", "all ages", b)))
cause_order <- unname(cause_words[c("ALL", names(groups), names(sets))])
tidy10 <- function(r) r %>% mutate(ages = band_label(band), cause = factor(words, cause_order)) %>%      # the layout of script 10's table of longer periods
  arrange(match(sex, c("men", "women", "persons")), match(band, names(bands)), match(period, names(long_periods)), cause) %>%
  transmute(sex, ages, period, cause, kind, deaths_north, deaths_south, rate_north = fx(rate_north, 4), rate_south = fx(rate_south, 4),
            gap = fx(gap, 4), gap_lo = fx(gap_lo, 4), gap_hi = fx(gap_hi, 4), rate_ratio = fx(ratio, 4), ratio_lo = fx(ratio_lo, 4), ratio_hi = fx(ratio_hi, 4),
            excess_points = fx(points, 2), points_lo = fx(points_lo, 2), points_hi = fx(points_hi, 2), share_of_gap_pct = fx(share, 1), share_lo = fx(share_lo, 1), share_hi = fx(share_hi, 1),
            gap_offset_pct = fx(offset, 1), model_excess_pct = fx(model_excess, 2), model_lo = fx(model_lo, 2), model_hi = fx(model_hi, 2))
as_text <- function(d) { f <- tempfile(fileext = ".csv"); write_csv(d, f, na = ""); on.exit(unlink(f)); read_csv(f, col_types = cols(.default = col_character()), na = character()) }
versus10 <- NULL                                         # for the North, every number must equal that of script 10: the files are compared as text
if (file.exists(in_script10)) {
  old <- read_csv(in_script10, col_types = cols(.default = col_character()), na = character()); mine <- as_text(tidy10(longer[["North"]]))
  stopifnot(identical(names(old), names(mine)), nrow(old) == nrow(mine))
  versus10 <- sum(vapply(names(old), function(cn) sum(old[[cn]] != mine[[cn]]), numeric(1)))
  stopifnot(versus10 == 0)
}
versus11 <- NULL                                         # and its excess deaths those of script 11
if (file.exists(in_script11)) {
  s11 <- read_csv(in_script11, show_col_types = FALSE) %>% filter(comparison == "N_vs_S", ages %in% band_label(names(bands))) %>%
    transmute(period, sex, ages, cause = as.character(cause), e11 = excess_deaths, lo11 = excess_lo, hi11 = excess_hi)
  versus11 <- bind_rows(by_long, by_move %>% filter(!period %in% names(long_periods))) %>% filter(area == "North") %>% mutate(ages = band_label(band), cause = words) %>%      # 2020-22 and 2023-25 are in both tables
    inner_join(s11, by = c("period", "sex", "ages", "cause")) %>% mutate(d = pmax(abs(excess - e11), abs(excess_lo - lo11), abs(excess_hi - hi11)))
  stopifnot(nrow(versus11) == (6 * length(bands) + (length(mids) - 2) * length(moving_bands)) * 3 * n_series, max(versus11$d) < 0.0501)      # script 11 writes one decimal
}

# ---- 5. the numbers ------------------------------------------------------------------------------------------------
area_order <- names(compared)
write_csv(by_long %>% mutate(ages = band_label(band), cause = factor(words, cause_order)) %>%
            arrange(match(area, area_order), match(sex, c("men", "women", "persons")), match(band, names(bands)), match(period, names(long_periods)), cause) %>%
            transmute(area, sex, ages, period, cause, kind, deaths_area = deaths_north, deaths_south, rate_area = fx(rate_north, 4), rate_south = fx(rate_south, 4),
                      gap = fx(gap, 4), gap_lo = fx(gap_lo, 4), gap_hi = fx(gap_hi, 4), rate_ratio = fx(ratio, 4), ratio_lo = fx(ratio_lo, 4), ratio_hi = fx(ratio_hi, 4),
                      excess_points = fx(points, 2), points_lo = fx(points_lo, 2), points_hi = fx(points_hi, 2), share_of_gap_pct = fx(share, 1), share_lo = fx(share_lo, 1), share_hi = fx(share_hi, 1),
                      gap_offset_pct = fx(offset, 1), model_excess_pct = fx(model_excess, 2), model_lo = fx(model_lo, 2), model_hi = fx(model_hi, 2),
                      person_years_area = round(person_years), expected_deaths = fx(expected, 1), excess_deaths = fx(excess, 1), excess_lo = fx(excess_lo, 1), excess_hi = fx(excess_hi, 1),
                      pct_of_north_excess_deaths = fx(pct_of_north_excess, 1), pct_of_north_person_years = fx(pct_of_north_py, 1)),
          file.path(outdir, "by_region_periods.csv"), na = "")
write_csv(by_move %>% mutate(ages = band_label(band), cause = factor(words, cause_order)) %>%
            arrange(match(area, area_order), match(sex, c("men", "women", "persons")), match(band, names(bands)), mid_year, cause) %>%
            transmute(area, sex, ages, period, mid_year, cause, kind, deaths_area = deaths_north, deaths_south, rate_area = fx(rate_north, 4), rate_south = fx(rate_south, 4),
                      excess_points = fx(points, 2), share_of_gap_pct = fx(share, 1), model_excess_pct = fx(model_excess, 2), model_lo = fx(model_lo, 2), model_hi = fx(model_hi, 2),
                      expected_deaths = fx(expected, 1), excess_deaths = fx(excess, 1), excess_lo = fx(excess_lo, 1), excess_hi = fx(excess_hi, 1),
                      pct_of_north_excess_deaths = fx(pct_of_north_excess, 1), pct_of_north_person_years = fx(pct_of_north_py, 1)),
          file.path(outdir, "by_region_moving.csv"), na = "")
write_csv(left %>% mutate(ages = band_label(band), cause = factor(words, cause_order)) %>%
            arrange(match(left_out, north_regions), match(sex, c("men", "women", "persons")), match(band, names(bands)), match(period, names(long_periods)), cause) %>%
            transmute(region_left_out = left_out, sex, ages, period, cause, deaths_rest_of_north = deaths_north, deaths_south, rate_rest_of_north = fx(rate_north, 4), rate_south = fx(rate_south, 4),
                      excess_points = fx(points, 2), model_excess_pct = fx(model_excess, 2), model_lo = fx(model_lo, 2), model_hi = fx(model_hi, 2),
                      whole_north_model_excess_pct = fx(north_excess, 2), whole_north_lo = fx(north_lo, 2), whole_north_hi = fx(north_hi, 2)),
          file.path(outdir, "north_without_each_region.csv"), na = "")
# standardised rates for every area, with intervals from the Poisson variance of the deaths
windows <- c(long_periods, moving[!names(moving) %in% names(long_periods)])
rates <- bind_rows(lapply(names(all_areas), function(a) bind_rows(lapply(names(windows), function(w) {
  yi <- match(windows[[w]], years); d <- apply(DA[[a]][, , , yi, drop = FALSE], 1:3, sum); p <- apply(PA[[a]][, , yi, drop = FALSE], 1:2, sum)
  bind_rows(lapply(names(sexes_in), function(sx) { s <- sexes_in[[sx]]; dd <- apply(d[s, , , drop = FALSE], 2:3, sum); pp <- colSums(p[s, , drop = FALSE])
    bind_rows(lapply(moving_bands, function(b) { idx <- bands[[b]]; wt <- 1e5 * esp[idx] / sum(esp[idx]) / pp[idx]
      bind_rows(lapply(rate_series, function(code) { dj <- rowSums(dd[idx, series_all[[code]], drop = FALSE])
        data.frame(area = a, period = w, n_years = length(yi), sex = sx, band = b, code, deaths = sum(dj), rate = sum(wt * dj), se = sqrt(sum(wt^2 * dj))) }))
    }))
  }))
}))))
stopifnot(nrow(rates) == length(all_areas) * length(windows) * 3 * length(moving_bands) * length(rate_series), !anyNA(rates))
chk <- rates %>% filter(area %in% names(compared)) %>%      # the rates of this table against those of steps 2 and 3
  inner_join(bind_rows(by_long, by_move %>% filter(!period %in% names(long_periods))) %>% transmute(area, period, sex, band, code, r2 = rate_north, d2 = deaths_north), by = c("area", "period", "sex", "band", "code"))
stopifnot(nrow(chk) == length(compared) * length(windows) * 3 * length(moving_bands) * length(rate_series), max(abs(chk$rate - chk$r2)) < 1e-9, all(chk$deaths == chk$d2))
write_csv(rates %>% mutate(cause = factor(unname(cause_words[code]), cause_order), ages = band_label(band)) %>%
            arrange(match(area, names(all_areas)), n_years, match(period, names(windows)), match(sex, c("men", "women", "persons")), match(band, names(bands)), cause) %>%
            transmute(area, part_of = ifelse(area %in% c("North", "South"), "", ifelse(area %in% south_regions, "South", "North")), period, n_years, sex, ages, cause, deaths,
                      lo = pmax(0, rate - z975 * se), hi = rate + z975 * se, rate = fx(rate, 4), rate_lo = fx(lo, 4), rate_hi = fx(hi, 4)) %>% select(-lo, -hi),
          file.path(outdir, "rates_by_region.csv"), na = "")

# ---- 6. figures ------------------------------------------------------------------------------------------------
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
# the element it applies to, and the style sheet is removed (as in scripts 4 to 17).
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
save_fig <- function(p, name, w, h, dpi = 300) {
  svg_file <- file.path(outdir, paste0(name, ".svg"))
  ggsave(svg_file, p, device = svglite::svglite, width = w, height = h)
  plain_svg(svg_file)
  ggsave(file.path(outdir, paste0(name, ".png")), p, width = w, height = h, dpi = dpi, bg = "white")
}
base_theme <- theme_minimal(base_size = 9, base_family = fig_font) +
  theme(text = element_text(colour = ink), axis.text = element_text(colour = ink2), panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = hair, linewidth = 0.25), strip.text = element_text(face = "bold", hjust = 0, colour = ink),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.margin = margin(0, 0, 0, 0), plot.margin = margin(6, 10, 6, 6))
signed <- function(v) sub("-", minus, as.character(v), fixed = TRUE)
strip  <- annotate("rect", xmin = 2019.5, xmax = 2022.5, ymin = -Inf, ymax = Inf, fill = shade)      # the pandemic years

# 6a. The excess of each northern region over the South at ages 25-49, all causes, persons, from the Poisson model, three-year moving periods
wrap_name <- function(v) sub(" and The Humber", " and\nThe Humber", v, fixed = TRUE)      # the longest name on two lines, so that it fits above a narrow panel
d_a <- by_move %>% filter(code == "ALL", sex == "persons", band == "25-49", area %in% north_regions) %>% mutate(panel = factor(wrap_name(area), wrap_name(north_regions)), what = "The region")
n_a <- by_move %>% filter(code == "ALL", sex == "persons", band == "25-49", area == "North") %>% select(mid_year, model_excess) %>%
  crossing(panel = factor(wrap_name(north_regions), wrap_name(north_regions))) %>% mutate(what = "The North as a whole")
stopifnot(nrow(d_a) == 5 * length(mids), nrow(n_a) == 5 * length(mids), !anyNA(d_a$model_lo))
p_a <- ggplot(d_a, aes(mid_year, model_excess)) + strip + geom_hline(yintercept = 0, colour = ref_col, linewidth = 0.4) +
  geom_ribbon(aes(ymin = model_lo, ymax = model_hi), fill = north_col, alpha = 0.18) +
  geom_line(data = n_a, aes(colour = what), linewidth = 0.5) + geom_line(aes(colour = what), linewidth = 0.7) +
  facet_wrap(~ panel, ncol = 5) + scale_colour_manual(values = c("The region" = north_col, "The North as a whole" = ink2), breaks = c("The region", "The North as a whole")) +
  scale_x_continuous(breaks = c(1990, 2005, 2020)) + scale_y_continuous(breaks = seq(-40, 140, 20), labels = signed) +
  labs(x = NULL, y = "Excess over the South in the death rate, %") + base_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing.x = unit(0.35, "cm"), legend.key.width = unit(0.9, "cm"), strip.text = element_text(face = "bold", hjust = 0, vjust = 0, colour = ink))
save_fig(p_a, "excess_by_region_25_49", 7.5, 3.3)

# 6b. The excess of each northern region in 2023-25 at ages 25-49, in points, divided among nine cause bands, women and men
band_key <- setNames(unname(cause_words[drawn_25_49]), drawn_25_49); band_key[["OTHER_DEM"]] <- "Other causes"; band_key[["ACC"]] <- "Accidents, without drug\nor alcohol poisoning"
rows_b <- c(north_regions, "North")
ypos <- setNames(c(rev(seq_along(north_regions)) + 1.3, 1), rows_b)      # the five regions from the top, and the North as a whole below them, set a little apart
d_b <- by_long %>% filter(period == "2023-25", band == "25-49", sex %in% c("women", "men"), area %in% rows_b, code %in% drawn_25_49) %>%
  mutate(Sex = factor(ifelse(sex == "women", "Women", "Men"), c("Women", "Men")), y = unname(ypos[area]), cause = factor(code, drawn_25_49)) %>% arrange(Sex, y, cause) %>%
  group_by(Sex, y) %>% mutate(xmax = cumsum(pmax(points, 0)), xmin = xmax - pmax(points, 0), nmin = cumsum(pmin(points, 0)), nmax = nmin - pmin(points, 0)) %>% ungroup()
t_b <- by_long %>% filter(period == "2023-25", band == "25-49", sex %in% c("women", "men"), area %in% rows_b, code == "ALL") %>%
  mutate(Sex = factor(ifelse(sex == "women", "Women", "Men"), c("Women", "Men")), y = unname(ypos[area]), what = "All causes")
stopifnot(nrow(d_b) == 2 * length(rows_b) * 9, nrow(t_b) == 2 * length(rows_b), !anyNA(d_b$y), !anyNA(t_b$y))
bars_b <- bind_rows(d_b %>% filter(points > 0) %>% transmute(Sex, y, cause, lo = xmin, hi = xmax), d_b %>% filter(points < 0) %>% transmute(Sex, y, cause, lo = nmin, hi = nmax))
p_b <- ggplot() + geom_rect(data = bars_b, aes(xmin = lo, xmax = hi, ymin = y - 0.33, ymax = y + 0.33, fill = cause)) +
  geom_vline(xintercept = 0, colour = ink2, linewidth = 0.3) +
  geom_point(data = t_b, aes(points, y, shape = what), colour = ink, size = 2, stroke = 0.9) +
  facet_wrap(~ Sex, ncol = 2) + scale_fill_manual(values = band_cols, labels = band_key, breaks = drawn_25_49) + scale_shape_manual(values = c("All causes" = 4)) +
  scale_y_continuous(breaks = unname(ypos), labels = c(north_regions, "The North as a whole"), expand = expansion(add = 0.5)) + scale_x_continuous(labels = signed) +
  guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2)) +
  labs(x = paste0("Excess over the South in 2023", dash, "25, % of the South", apos, "s death rate"), y = NULL) + base_theme +
  theme(panel.grid.major.y = element_blank(), panel.spacing = unit(0.5, "cm"), axis.text.y = element_text(colour = ink), legend.position = "right", legend.justification = "center",
        legend.key.height = unit(0.4, "cm"), legend.key.width = unit(0.45, "cm"))
save_fig(p_b, "excess_by_cause_and_region_2023_25", 7.5, 3.2)

# 6c. Death rates from all causes at ages 25-49 in each of the nine regions, persons, three-year moving periods: a panel for each region, the other eight in grey
part_names <- c("Regions of the North", "Regions of the South outside London", "London")
area_cols  <- setNames(c(north_col, south_col, london_col), part_names)
d_c <- rates %>% filter(code == "ALL", sex == "persons", band == "25-49", n_years == 3, area %in% regions) %>%
  mutate(mid_year = as.integer(substr(period, 1, 4)) + half, panel = factor(wrap_name(area), wrap_name(regions)),
         part = factor(ifelse(area %in% north_regions, part_names[1], ifelse(area == "London", part_names[3], part_names[2])), part_names))
stopifnot(nrow(d_c) == 9 * length(mids), !anyNA(d_c$panel))
grey_c <- bind_rows(lapply(regions, function(r) d_c %>% filter(area != r) %>% mutate(panel = factor(wrap_name(r), levels(d_c$panel)))))      # in each panel, the other eight regions
stopifnot(nrow(grey_c) == 9 * 8 * length(mids))
p_c <- ggplot(d_c, aes(mid_year, rate)) + strip +
  geom_line(data = grey_c, aes(group = area), colour = "#D4D3CC", linewidth = 0.35) +
  geom_ribbon(aes(ymin = rate - z975 * se, ymax = rate + z975 * se, fill = part), alpha = 0.2, show.legend = FALSE) + geom_line(aes(colour = part), linewidth = 0.8) +
  facet_wrap(~ panel, ncol = 5) + scale_colour_manual(values = area_cols, breaks = part_names) + scale_fill_manual(values = area_cols, breaks = part_names) +
  scale_x_continuous(breaks = c(1990, 2005, 2020)) + scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Deaths per 100,000 a year") + base_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing.x = unit(0.35, "cm"), panel.spacing.y = unit(0.4, "cm"), legend.key.width = unit(0.9, "cm"),
        strip.text = element_text(face = "bold", hjust = 0, vjust = 0, colour = ink))
save_fig(p_c, "death_rates_by_region_25_49", 7.5, 5.2)

# ---- 7. captions, as text ---------------------------------------------------------------------------------------
src <- "Sources: ONS death registrations by region (December 2026), in which each death is counted in one cause group; ONS mid-year population estimates by region."
south_is <- "The South is the East of England, the South East, the South West and London."
captions <- c(
  "excess_by_region_25_49",
  paste0("The excess of each northern region over the South in the death rate from all causes at ages 25", dash, "49. Persons; three-year moving periods, 1981", dash, "83 to 2023", dash,
         "25, drawn at their middle year. Percentage by which the region", apos, "s death rate exceeds the South", apos, "s, from the Poisson model of the 2026 paper (deaths on area,",
         " five-year age group and sex, with log population as offset); the band is the 95% confidence interval. The grey line is the North as a whole, the five regions together.",
         " Deaths are counted by year of registration. The grey strip marks 2020", dash, "22. ", south_is),
  "",
  "excess_by_cause_and_region_2023_25",
  paste0("The excess of each northern region over the South at ages 25", dash, "49 in 2023", dash, "25, divided among nine groups of causes, for women and men. Each band is the gap",
         " between the region", apos, "s and the South", apos, "s death rates from one group of causes, directly age-standardised to the 2013 European Standard Population, as a",
         " percentage of the South", apos, "s rate from all causes; a band to the left of zero is a group with a lower rate in the region. The cross is the gap from all causes, which",
         " the bands add up to. The lowest bar is the North as a whole, the five regions together. Other causes are diabetes, dementia, digestive disease, other mental, behavioural",
         " and neurological conditions, genitourinary disease, ill-defined causes, other external causes, COVID-19 and all other causes. Deaths are counted by year of registration. ", south_is),
  "",
  "death_rates_by_region_25_49",
  paste0("Death rates from all causes at ages 25", dash, "49 in each of the nine regions of England. Persons; three-year moving periods, 1981", dash, "83 to 2023", dash, "25, drawn at",
         " their middle year; directly age-standardised to the 2013 European Standard Population within the age band; the band is the 95% confidence interval. Upper row: the five",
         " regions of the North. Lower row: the four regions of the South. In each panel the other eight regions are drawn in grey. Deaths are counted by year of registration.",
         " The grey strip marks 2020", dash, "22."),
  "", src)
writeLines(enc2utf8(captions), file.path(outdir, "regions_captions.txt"), useBytes = TRUE)

# ---- 8. summary ------------------------------------------------------------------------------------------------
width_before <- options(width = 220)
show <- function(d) print(as.data.frame(d), row.names = FALSE)
ci <- function(v, lo, hi, d = 1) ifelse(is.na(v), "", sprintf(paste0("%.", d, "f (%.", d, "f to %.", d, "f)"), v, lo, hi))
cat("\nThe nine regions, written to", normalizePath(outdir), "\n")
cat("Deaths by region add up to the December extract, and populations by region to the population file of the other scripts, in every cell.\n")
if (!is.null(versus10)) cat("For the North, every number equals that of script 10 (", versus10, " differences in its table of longer periods).\n", sep = "") else cat("Script 10's table was not found, so the results for the North were not compared with it.\n")
if (!is.null(versus11)) cat(sprintf("For the North, excess deaths equal those of script 11 in %s rows (largest difference %.2f; script 11 writes one decimal).\n", format(nrow(versus11), big.mark = ","), max(versus11$d))) else
  cat("Script 11's table was not found, so the excess deaths for the North were not compared with it.\n")
if (unfitted > 0) cat("Poisson models not fitted because one area had no deaths:", unfitted, "\n")
cat("\nExcess over the South in the death rate from all causes at ages 25-49, persons, % (95% interval), from the Poisson model\n")
show(by_long %>% filter(code == "ALL", sex == "persons", band == "25-49") %>% transmute(area = factor(area, area_order), period = factor(period, names(long_periods)), v = ci(model_excess, model_lo, model_hi)) %>%
       arrange(area, period) %>% pivot_wider(names_from = period, values_from = v))
cat("\nThe North with one region left out: excess over the South from all causes at ages 25-49, persons, % (95% interval), from the Poisson model\n")
show(bind_rows(left %>% filter(code == "ALL", sex == "persons", band == "25-49") %>% transmute(left_out = paste(left_out, "left out"), period, v = ci(model_excess, model_lo, model_hi)),
               by_long %>% filter(area == "North", code == "ALL", sex == "persons", band == "25-49") %>% transmute(left_out = "None: the whole North", period, v = ci(model_excess, model_lo, model_hi))) %>%
       mutate(left_out = factor(left_out, c(paste(north_regions, "left out"), "None: the whole North")), period = factor(period, names(long_periods))) %>% arrange(left_out, period) %>%
       pivot_wider(names_from = period, values_from = v))
cat("\nThe excess of each area in 2023-25 by sex, and at other ages for persons\n")
show(bind_rows(by_long %>% filter(code == "ALL", period == "2023-25", band == "25-49", sex != "persons") %>% transmute(area, what = paste("25-49", sex), v = ci(model_excess, model_lo, model_hi)),
               by_long %>% filter(code == "ALL", period == "2023-25", band %in% c("50-74", "75+", "<75", "All ages"), sex == "persons") %>% transmute(area, what = band_label(band), v = ci(model_excess, model_lo, model_hi))) %>%
       mutate(area = factor(area, area_order)) %>% arrange(area) %>% pivot_wider(names_from = what, values_from = v))
cat("\nAges 25-49, persons, 2023-25: excess deaths over the three years (observed minus expected at the South's rates), and each area's share of the North's excess deaths and of its person-years, %\n")
show(by_long %>% filter(code == "ALL", period == "2023-25", band == "25-49", sex == "persons") %>%
       transmute(area = factor(area, area_order), deaths = format(deaths_north, big.mark = ","), excess_deaths = sprintf("%s (%s to %s)", format(round(excess), big.mark = ","), format(round(excess_lo), big.mark = ","), format(round(excess_hi), big.mark = ",")),
                 share_of_excess = sprintf("%.1f", pct_of_north_excess), share_of_person_years = sprintf("%.1f", pct_of_north_py)) %>% arrange(area))
cat("\nAges 25-49, persons, 2023-25: the excess in points from each cause band (they add up to the first column)\n")
show(by_long %>% filter(code %in% c("ALL", drawn_25_49, "DAS"), period == "2023-25", band == "25-49", sex == "persons") %>%
       transmute(area = factor(area, area_order), cause = factor(code, c("ALL", "DAS", rev(drawn_25_49))), v = sprintf("%.1f", points)) %>% arrange(area, cause) %>% pivot_wider(names_from = cause, values_from = v))
cat("\nAges 25-49, persons: excess from the Poisson model within drug-related deaths, alcohol-related deaths and suicide, 2011-19 and 2023-25, % (95% interval)\n")
show(by_long %>% filter(code %in% c("DRUG", "ALC", "SUI"), period %in% c("2011-19", "2023-25"), band == "25-49", sex == "persons") %>%
       transmute(area = factor(area, area_order), what = paste(words, period), v = ci(model_excess, model_lo, model_hi, 0)) %>% arrange(area) %>% pivot_wider(names_from = what, values_from = v))
cat("\nDeath rates from all causes at ages 25-49 per 100,000 a year, persons, by region\n")
show(rates %>% filter(code == "ALL", sex == "persons", band == "25-49", period %in% names(long_periods), area %in% c(regions, "North", "South")) %>%
       transmute(area = factor(area, c(regions, "North", "South")), period = factor(period, names(long_periods)), v = sprintf("%.1f", rate)) %>% arrange(area, period) %>% pivot_wider(names_from = period, values_from = v))
options(width_before)
