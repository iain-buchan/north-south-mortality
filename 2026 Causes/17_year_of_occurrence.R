# =====================================================================
# North-South divide in English mortality by cause of death, 1981-2025
# Script 17 of 17: the northern excess by year of occurrence in place of year of registration, and the
#                 time between a death and its registration in North and South
#
# Iain Buchan, 16 Dec 2026. Exploratory work in progress; not peer reviewed.
#
# Why
#   Scripts 1 to 16 count each death in the year it was registered, as ONS statistics do. A death
#   referred to a coroner is registered after the inquest, often many months after it happened, and
#   nearly all drug-related deaths, suicides and accidents are such deaths. If registration takes
#   longer in one area than in the other, or the time it takes changes, counts by year of registration
#   move deaths between periods differently in North and South. In December 2026 ONS tabulated the
#   deaths of the December extract by year of occurrence as well. This script measures the time to
#   registration in each area and repeats the main analysis, that of script 10, on year of occurrence.
#
# The two tabulations
#   by registration   deaths registered in each year from 1981 to 2025: the December 2026 extract of scripts 10 to 16
#   by occurrence     the same deaths by the year in which they occurred, 1981 to 2025
#   Both have the 18 cause groups of script 10, by area (North, South, London), sex and five-year age
#   group. The script checks that the second holds no death that the first lacks: in every cause,
#   area, sex and age group it has no more deaths than the first, and at the end of no year have
#   more deaths been registered than had occurred. What the second lacks are the deaths registered
#   from 1981 that occurred before 1981. It appears therefore to hold only deaths registered by the
#   end of 2025 (not yet confirmed with ONS): a death that occurred by 2025 but was registered later
#   is in neither tabulation, and the latest years of occurrence are incomplete.
#
# What it does (North v South including London unless stated; men, women and persons)
#   1  Reads the two tabulations and checks them, cell by cell.
#   2  The backlog. At the end of year Y some deaths have occurred but are not yet registered. Their
#      number is
#          backlog(Y) = b0 + (deaths that occurred from 1981 to Y) - (deaths registered from 1981 to Y),
#      where b0, the deaths registered from 1981 that occurred earlier, is the total by registration
#      minus the total by occurrence. This is exact for the deaths registered by the end of 2025. It is
#      given for every cause, area (with London and the rest of the South apart), sex, age band and
#      year, in deaths and in days: 365.25 x backlog / deaths registered in the year. If deaths and
#      delays were steady, the days would be the mean time from death to registration. The backlog at
#      the end of 2023 or 2024 leaves out deaths still unregistered at the end of 2025, so it is
#      understated; at the end of 2025 it cannot be measured.
#   3  Repeats steps 3 to 6 of script 10 on each tabulation, with the same code and the same random
#      numbers: standardised rates, the northern excess in points and each cause's share of the gap,
#      with intervals from 10,000 simulated sets of deaths, and the northern excess from the Poisson
#      model of the 2026 paper. Three-year moving periods and the six longer periods; eight age bands.
#      The results by registration must equal those written by script 10, where it has been run.
#   4  Fits the Poisson model on both tabulations for single years and for three-year moving periods,
#      for all causes and six other series at ages 25-49, under 75 and all ages. The 2026 paper
#      reports this model year by year.
#   5  Sets the two side by side. A period by occurrence is marked
#          complete          if it ends by 2022: every death in it had at least three years to be registered;
#          nearly complete   if it ends in 2023: at least two years;
#          incomplete        if it ends later.
#      No interval is given for a difference between the two tabulations: they hold mostly the same deaths.
#   6  2023-25. Deaths in 2023-25 = deaths registered in 2023-25, less those among them that occurred
#      earlier (the backlog at the end of 2022, which is known), plus those still to be registered
#      (the backlog at the end of 2025, which is not). For three assumptions about the second backlog -
#      as many days of deaths as at the end of 2019, of 2022 or of 2023, in each area - the script
#      gives the deaths that would have occurred and the northern excess that follows: the excess by
#      registration multiplied by the ratio of the two areas' corrections. That is exact if the
#      correction is the same proportion at every age and in each sex. These are assumptions, not estimates.
#   7  Three figures, for persons:
#        the northern excess at ages 25-49 in points, from all causes and from each of the nine bands that
#        script 10 draws, by registration and by occurrence, in three-year moving periods;
#        the backlog at ages 25-49 in days, in the North, the South outside London and London, for six series;
#        the northern excess from the Poisson model by single year, at ages 25-49 and under 75, on both tabulations.
#
# Checks made when the script runs
#   Each workbook: its shape, and the 18 groups against all causes in every cell.
#   The two tabulations: no more deaths by occurrence than by registration in any cause, area, sex and
#   age group, and no negative backlog in any of these in any year.
#   By registration, every number equals that of script 10, where its tables are present.
#   The points add up to the northern excess and the shares to 100, on both tabulations.
#   Deaths by occurrence in 2023-25 equal deaths registered in 2023-25 less the backlog at the end of 2022.
#
# Data (in ./data)
#   deathsnorthsouthlondon1981to2025causegroups.xlsx   ONS extract of December 2026, by year of registration
#   deathsregionsandoccurrence1981to2025.xlsx          further ONS tables of December 2026; sheet '2_Year_Of_Occurrence'
#                                                      (both saved without a password)
#   nomis_pop_nsl_1981_2025.csv                        ONS mid-year population estimates
#
# Outputs (written to ./output/year_of_occurrence)
#   registered_and_occurred_by_year.csv       deaths by year on each tabulation, with the backlog, for every series, area, sex and age band
#   by_occurrence_moving.csv                  every measure of script 10 by year of occurrence, three-year moving periods
#   by_occurrence_periods.csv                 the same for the six longer periods
#   occurrence_against_registration.csv       the two tabulations side by side, for the moving and the longer periods
#                                             (2020-22 and 2023-25 are listed once, with the longer periods)
#   model_excess_by_year_and_basis.csv        step 4: the Poisson model for single years and moving periods, on both
#   registration_timing_2023_25.csv           step 6
#   excess_by_occurrence_25_49, registration_backlog_25_49, excess_by_single_year      each as .svg and .png
#   year_of_occurrence_captions.txt           the captions, as text
#   The figures carry no title or caption, so that captions can be set as text beside them.
#
# Needs: readxl, dplyr (1.1.0 or later), tidyr, readr, ggplot2 (3.4.0 or later), svglite (installed automatically if absent).
# About six minutes.
# =====================================================================

pkgs <- c("readxl", "dplyr", "tidyr", "readr", "ggplot2", "svglite")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
stopifnot(packageVersion("ggplot2") >= "3.4.0", packageVersion("dplyr") >= "1.1.0")
if (!isTRUE(l10n_info()[["UTF-8"]]))                     # the minus signs and dashes in the labels need a UTF-8 locale
  for (loc in c("en_GB.UTF-8", "C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break

# ---- configuration ---------------------------------------------------
ext_file    <- file.path("data", "deathsnorthsouthlondon1981to2025causegroups.xlsx")       # by year of registration
occ_file    <- file.path("data", "deathsregionsandoccurrence1981to2025.xlsx")              # by year of occurrence
pop_file    <- file.path("data", "nomis_pop_nsl_1981_2025.csv")
in_script10 <- file.path("output", "cause_groups", c("excess_by_cause_group_moving.csv", "excess_by_cause_group_periods.csv"))      # compared if present
outdir      <- file.path("output", "year_of_occurrence")
fig_font    <- "Arial"
years <- 1981:2025
half  <- 1                                               # years either side of the middle year: three-year moving periods
mids  <- 1982:2024
long_periods <- list("1981-90" = 1981:1990, "1991-2000" = 1991:2000, "2001-10" = 2001:2010,
                     "2011-19" = 2011:2019, "2020-22" = 2020:2022, "2023-25" = 2023:2025)
complete_to <- 2022                                      # deaths that occurred by the end of this year had at least three years to be registered
ages  <- c("<1", "01-04", "05-09", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49",
           "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85+")
esp   <- c(1000, 4000, 5500, 5500, 5500, 6000, 6000, 6500, 7000, 7000, 7000, 7000, 6500, 6000, 5500, 5000, 4000, 2500, 2500)      # 2013 European Standard Population
bands <- list("0-24" = 1:6, "25-49" = 7:11, "50-74" = 12:16, "75+" = 17:19, "<75" = 1:16, "All ages" = 1:19,
              "25-44" = 7:10, "1-24" = 2:6)              # as script 10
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
cause_words <- c(groups, CANCER = "Cancer", OTHER = "Other causes", OTHER_DEM = "Other causes with dementia", OTHER2018 = "Causes not named in the 2018 paper",
                 DAS = "Drug-related, alcohol-related and suicide together", NOT_HIV = "All causes other than HIV", ALL = "All causes")
cause_words[c("DEMENTIA", "MENT_NEURO", "ILLDEF")] <- c(paste0("Dementia and Alzheimer", apos, "s disease"), "Other mental, behavioural and neurological",
                                                         "Symptoms, signs and ill-defined causes")
drawn_25_49 <- c("CVD", "RESP", "CANCER", "OTHER_DEM", "HIV", "ALC", "DRUG", "SUI", "ACC")             # the nine bands that script 10 draws at ages 25-49
stopifnot(setequal(unlist(series[drawn_25_49]), names(groups)), !anyDuplicated(unlist(series[drawn_25_49])))
model_series <- c("ALL", "DRUG", "ALC", "SUI", "ACC", "CVD", "DAS")      # step 4: the series and age bands of the yearly Poisson models
model_bands  <- c("25-49", "<75", "All ages")
area_parts <- list(North = "North", South = c("South", "London"), SouthXL = "South", London = "London")      # in the workbooks 'South' means the South excluding London
bases <- c(registration = "by year of registration", occurrence = "by year of occurrence")
backlog_as_at <- c("2019" = "as at the end of 2019", "2022" = "as at the end of 2022", "2023" = "as measured at the end of 2023")      # step 6
n_sim <- 10000
seed  <- 20261202                                        # the seed of script 10, so that the results by registration are its results
ink <- "#0B0B0B"; ink2 <- "#52514E"; hair <- "#E1E0D9"; shade <- "#F0EFEC"; ref_col <- "#C3C2B7"
basis_cols <- c("Year of registration" = "#52514E", "Year of occurrence" = "#6250D6")
area_cols  <- c("North" = "#EB6834", "South excluding London" = "#2A78D6", "London" = "#1BAF7A")      # as script 15

for (f in c(ext_file, occ_file, pop_file))
  if (!file.exists(f)) stop("Cannot find '", f, "' from ", getwd(), " - setwd() to the '2026 Causes' folder.")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
span <- function(from, to) ifelse(from %/% 100 == to %/% 100, sprintf("%d-%02d", from, to %% 100), sprintf("%d-%d", from, to))      # 2023-25, 1999-2001
z975 <- qnorm(0.975)
stopifnot(complete_to + 3 == max(years), complete_to == max(long_periods[["2020-22"]]))

# ---- 1. the two tabulations ---------------------------------------------------------------------------
read_deaths <- function(file, sheet) {
  raw <- read_excel(file, sheet = sheet)
  stopifnot(identical(names(raw), c("Cause", "RegionGroup", "Sex", "Agegroup", as.character(years))))
  raw <- raw %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "deaths") %>%
    transmute(cause = Cause, region = RegionGroup, sex = unname(c(Male = "M", Female = "F")[Sex]), age = Agegroup, year = as.integer(year), deaths = as.numeric(deaths))
  stopifnot(nrow(raw) == 2262 * 45, !anyNA(raw), all(raw$age %in% ages), setequal(raw$region, c("North", "South", "London")),
            setequal(raw$cause, c("All causes", "Obesity", groups)), all(raw$deaths >= 0), all(raw$deaths == round(raw$deaths)),
            !any(duplicated(raw[, c("cause", "region", "sex", "age", "year")])))
  x <- expand_grid(cause = c("All causes", unname(groups)), region = c("North", "South", "London"), sex = c("M", "F"), age = ages, year = years) %>%
    left_join(raw, by = c("cause", "region", "sex", "age", "year"))
  absent <- filter(x, is.na(deaths))                     # the only cells absent are suicides below age 10, which ONS does not produce: set to zero
  stopifnot(all(absent$cause == "Suicide"), setequal(absent$age, ages[1:3]), nrow(absent) == 3 * 2 * 3 * length(years))
  x$deaths[is.na(x$deaths)] <- 0
  x$code <- ifelse(x$cause == "All causes", "ALL", names(groups)[match(x$cause, groups)])
  x
}
dn <- list(area = names(area_parts), sex = c("M", "F"), age = ages, cause = names(groups), year = as.character(years))
as_array <- function(x) {                                # deaths by area, sex, age group, cause group and year
  D <- array(0, lengths(dn), dn); A <- array(0, lengths(dn[-4]), dn[-4])
  for (a in names(area_parts)) {
    g <- x %>% filter(region %in% area_parts[[a]]) %>% group_by(code, sex, age, year) %>% summarise(deaths = sum(deaths), n = n(), .groups = "drop")
    stopifnot(all(g$n == length(area_parts[[a]])))
    gg <- g[g$code != "ALL", ]; ga <- g[g$code == "ALL", ]
    D[cbind(match(a, dn$area), match(gg$sex, dn$sex), match(gg$age, ages), match(gg$code, names(groups)), match(gg$year, years))] <- gg$deaths
    A[cbind(match(a, dn$area), match(ga$sex, dn$sex), match(ga$age, ages), match(ga$year, years))] <- ga$deaths
  }
  stopifnot(all(apply(D, c(1, 2, 3, 5), sum) == A),      # the 18 groups add up to all causes in every cell, so each death is counted once
            all(D["South", , , , ] == D["SouthXL", , , , ] + D["London", , , , ]))
  D
}
Dr <- as_array(read_deaths(ext_file, "Data"))            # by year of registration
Do <- as_array(read_deaths(occ_file, "2_Year_Of_Occurrence"))      # by year of occurrence
pop <- read_csv(pop_file, show_col_types = FALSE) %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "pop") %>%
  transmute(region = area, sex, age = ages[age], year = as.integer(year), pop = as.numeric(pop))
stopifnot(nrow(pop) == 3 * 2 * 19 * length(years), !anyNA(pop), all(pop$pop > 0), setequal(pop$region, c("North", "South", "London")))
P <- array(0, lengths(dn[-4]), dn[-4])
for (a in names(area_parts)) {
  q <- pop %>% filter(region %in% area_parts[[a]]) %>% group_by(sex, age, year) %>% summarise(pop = sum(pop), n = n(), .groups = "drop")
  stopifnot(all(q$n == length(area_parts[[a]])))
  P[cbind(match(a, dn$area), match(q$sex, dn$sex), match(q$age, ages), match(q$year, years))] <- q$pop
}
stopifnot(all(P > 0), all(P["South", , , ] == P["SouthXL", , , ] + P["London", , , ]))

# ---- 2. the backlog -------------------------------------------------------------------------------------
# In each cause, area, sex and age group the deaths by occurrence are among those by registration: none more in total, and
# at the end of no year have fewer deaths occurred than have been registered, once the deaths that occurred before 1981 are counted.
b0 <- apply(Dr, 1:4, sum) - apply(Do, 1:4, sum)          # deaths registered from 1981 that occurred earlier
stopifnot(all(b0 >= 0))
Bk <- aperm(sweep(apply(Do - Dr, 1:4, cumsum), 2:5, b0, "+"), c(2, 3, 4, 5, 1))      # the backlog at the end of each year
dimnames(Bk) <- dn
stopifnot(all(dim(Bk) == dim(Dr)), all(Bk >= 0), all(Bk[, , , , as.character(max(years))] == 0),
          all(Bk[, , , , "1981"] == b0 + Do[, , , , "1981"] - Dr[, , , , "1981"]))
sex_sets   <- list(men = "M", women = "F", persons = c("M", "F"))
series_all <- c(list(ALL = names(groups)), series)
kinds      <- c("all", rep("group", length(groups)), rep("groups together", length(sets)))
dy <- list(area = dn$area, sex = names(sex_sets), band = names(bands), code = names(series_all), year = dn$year)
pooled <- function(X) {                                  # sums over the sexes of a set, the age groups of a band and the cause groups of a series
  out <- array(NA_real_, lengths(dy), dy)
  for (sx in names(sex_sets)) for (b in names(bands)) for (code in names(series_all))
    out[, sx, b, code, ] <- apply(X[, sex_sets[[sx]], bands[[b]], series_all[[code]], , drop = FALSE], c(1, 5), sum)
  out
}
REG <- pooled(Dr); OCC <- pooled(Do); BKL <- pooled(Bk)
stopifnot(!anyNA(REG), !anyNA(OCC), !anyNA(BKL), all(BKL >= 0))
by_year <- as.data.frame.table(REG, responseName = "registered", stringsAsFactors = FALSE) %>%
  mutate(occurred = as.vector(OCC), backlog = as.vector(BKL), year = as.integer(year),
         backlog = ifelse(year == max(years), NA, backlog),                                    # at the end of 2025 it cannot be measured
         backlog_days = ifelse(registered > 0, 365.25 * backlog / registered, NA),
         backlog_measure = ifelse(year == max(years), "cannot be measured", ifelse(year > complete_to, "understated", "complete")))
stopifnot(nrow(by_year) == prod(lengths(dy)))

# ---- 3. the analysis of script 10 on each tabulation ----------------------------------------------------
# The functions below are those of script 10, with the deaths passed in. With the same seed they give, by registration,
# the numbers that script 10 writes.
n_age <- length(ages); n_cause <- length(groups)
P2 <- P[c("North", "South"), , , ]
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
analyse <- function(D, yrs, period, mid_year, model_for) {   # D: deaths by area (North, South), sex, age group, cause group and year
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
both <- lapply(list(registration = Dr, occurrence = Do), function(D4) {
  D <- D4[c("North", "South"), , , , ]
  list(moving = finish(bind_rows(lapply(mids, function(mid) analyse(D, (mid - half):(mid + half), span(mid - half, mid + half), mid, "ALL")))),
       longer = finish(bind_rows(lapply(names(long_periods), function(p) analyse(D, long_periods[[p]], p, NA, c(names(series), "ALL"))))))
})

# checks, as in script 10: the points add up to the northern excess and the shares to 100, however the groups are put together
n_series <- length(series) + 1
adds_up <- function(r, part) {
  s <- r %>% group_by(sex, band, period) %>% summarise(p = sum(points[code %in% part]) - points[code == "ALL"], s = sum(share[code %in% part]) - 100, n = sum(code %in% part), .groups = "drop")
  all(s$n == length(part)) && max(abs(c(s$p, s$s))) < 1e-8
}
for (r in both) {
  stopifnot(nrow(r$moving) == length(mids) * 3 * length(bands) * n_series, nrow(r$longer) == length(long_periods) * 3 * length(bands) * n_series,
            !anyNA(r$moving[, c("gap", "points", "points_lo", "points_hi", "share")]), !anyNA(r$moving$model_excess[r$moving$code == "ALL"]),
            adds_up(r$moving, names(groups)), adds_up(r$longer, names(groups)), adds_up(r$moving, drawn_25_49), adds_up(r$longer, drawn_25_49))
}
fx <- function(v, d) ifelse(is.na(v), NA_character_, formatC(round(v, d) + 0, format = "f", digits = d))      # numbers for the files, as text with fixed decimals: no 1e-04 and no -0
band_label <- function(b) ifelse(b == "75+", "75 and over", ifelse(b == "<75", "under 75", ifelse(b == "All ages", "all ages", b)))
cause_order <- unname(cause_words[c("ALL", names(groups), names(sets))])
tidy <- function(r) r %>% mutate(ages = band_label(band), cause = factor(words, cause_order)) %>%      # the layout of script 10's files
  arrange(match(sex, c("men", "women", "persons")), match(band, names(bands)), mid_year, match(period, names(long_periods)), cause) %>%
  transmute(sex, ages, period, mid_year, cause, kind, deaths_north, deaths_south, rate_north = fx(rate_north, 4), rate_south = fx(rate_south, 4),
            gap = fx(gap, 4), gap_lo = fx(gap_lo, 4), gap_hi = fx(gap_hi, 4), rate_ratio = fx(ratio, 4), ratio_lo = fx(ratio_lo, 4), ratio_hi = fx(ratio_hi, 4),
            excess_points = fx(points, 2), points_lo = fx(points_lo, 2), points_hi = fx(points_hi, 2), share_of_gap_pct = fx(share, 1), share_lo = fx(share_lo, 1), share_hi = fx(share_hi, 1),
            gap_offset_pct = fx(offset, 1), model_excess_pct = fx(model_excess, 2), model_lo = fx(model_lo, 2), model_hi = fx(model_hi, 2))
# By registration, every number must equal that of script 10: the files are compared as text.
as_text <- function(d) { f <- tempfile(fileext = ".csv"); write_csv(d, f, na = ""); on.exit(unlink(f)); read_csv(f, col_types = cols(.default = col_character()), na = character()) }
versus10 <- NULL
if (all(file.exists(in_script10))) {
  mine <- list(as_text(tidy(both$registration$moving)), as_text(tidy(both$registration$longer) %>% select(-mid_year)))
  versus10 <- vapply(1:2, function(i) {
    old <- read_csv(in_script10[i], col_types = cols(.default = col_character()), na = character())
    stopifnot(identical(names(old), names(mine[[i]])), nrow(old) == nrow(mine[[i]]))
    sum(vapply(names(old), function(cn) sum(old[[cn]] != mine[[i]][[cn]]), numeric(1)))
  }, numeric(1))
  stopifnot(all(versus10 == 0))
}
status <- function(last_year) ifelse(last_year <= complete_to, "complete", ifelse(last_year == complete_to + 1, "nearly complete", "incomplete"))
last_of <- function(period) {                            # the last year of a period written as '2023-25', '1999-2001' or '2021'
  from <- as.integer(substr(period, 1, 4)); to <- suppressWarnings(as.integer(sub("^[0-9]{4}-?", "", period)))
  ifelse(is.na(to), from, ifelse(to > 99, to, 100 * (from %/% 100) + to))
}
stopifnot(all(last_of(c("1981-90", "1999-2001", "2023-25", "2021")) == c(1990, 2001, 2025, 2021)), all(last_of(names(long_periods)) == vapply(long_periods, max, numeric(1))))
write_csv(tidy(both$occurrence$moving) %>% mutate(occurrence_data = status(last_of(as.character(period)))), file.path(outdir, "by_occurrence_moving.csv"), na = "")
write_csv(tidy(both$occurrence$longer) %>% mutate(occurrence_data = status(last_of(as.character(period)))) %>% select(-mid_year), file.path(outdir, "by_occurrence_periods.csv"), na = "")

# ---- 4. the Poisson model for single years and moving periods, on both tabulations -----------------------
model_only <- function(D, yrs) {                         # the model of the 2026 paper for the series and age bands of step 4
  yi <- match(yrs, years); d <- apply(D[, , , , yi, drop = FALSE], 1:4, sum); p <- apply(P2[, , , yi, drop = FALSE], 1:3, sum)
  bind_rows(lapply(names(sexes_in), function(sx) { ss <- sexes_in[[sx]]
    bind_rows(lapply(model_bands, function(b) bind_rows(lapply(model_series, function(code) {
      idx <- bands[[b]]; j <- match(series_all[[code]], names(groups))
      mod <- model_excess(lapply(setNames(ss, ss), function(s) apply(d[, s, , j, drop = FALSE], c(1, 3), sum)), lapply(setNames(ss, ss), function(s) p[, s, ]), idx)
      data.frame(sex = sx, band = b, code, deaths_north = sum(d["North", ss, idx, j]), deaths_south = sum(d["South", ss, idx, j]), model_excess = mod[1], model_lo = mod[2], model_hi = mod[3])
    }))))
  }))
}
windows <- c(setNames(as.list(years), years), setNames(lapply(mids, function(m) (m - half):(m + half)), span(mids - half, mids + half)))      # single years, then three-year moving periods
models <- bind_rows(lapply(names(bases), function(bs) {
  D <- list(registration = Dr, occurrence = Do)[[bs]][c("North", "South"), , , , ]
  bind_rows(lapply(names(windows), function(w) model_only(D, windows[[w]]) %>% mutate(basis = bs, period = w, n_years = length(windows[[w]]), last_year = max(windows[[w]]))))
}))
stopifnot(nrow(models) == 2 * length(windows) * 3 * length(model_bands) * length(model_series), !anyNA(models$model_excess[models$code == "ALL"]))
# where script 10's model is fitted too (all causes, moving periods), the two fits agree
chk <- models %>% filter(code == "ALL", n_years == 3) %>% inner_join(bind_rows(lapply(names(bases), function(bs) both[[bs]]$moving %>% filter(code == "ALL") %>% transmute(basis = bs, period, sex, band, m10 = model_excess))),
                                                                      by = c("basis", "period", "sex", "band"))
stopifnot(nrow(chk) == 2 * length(mids) * 3 * length(model_bands), max(abs(chk$model_excess - chk$m10)) < 1e-9)
write_csv(models %>% mutate(cause = factor(unname(cause_words[code]), cause_order), ages = band_label(band)) %>%
            arrange(n_years, last_year, match(sex, names(sexes_in)), match(band, names(bands)), cause, match(basis, names(bases))) %>%
            transmute(period, n_years, sex, ages, cause, basis = unname(bases[basis]), occurrence_data = ifelse(basis == bases[["occurrence"]], status(last_year), ""),
                      deaths_north, deaths_south, model_excess_pct = fx(model_excess, 2), model_lo = fx(model_lo, 2), model_hi = fx(model_hi, 2)),
          file.path(outdir, "model_excess_by_year_and_basis.csv"), na = "")

# ---- 5. the two tabulations side by side -------------------------------------------------------------------
side <- function(part) inner_join(both$registration[[part]], both$occurrence[[part]], by = c("sex", "band", "period", "mid_year", "code", "kind", "words"), suffix = c("_r", "_o"))
sides <- bind_rows(side("moving") %>% filter(!period %in% names(long_periods)) %>% mutate(periods = "three-year moving"),      # 2020-22 and 2023-25 are in both: taken from the longer
                   side("longer") %>% mutate(periods = "longer"))                                                              # periods, where the model is fitted for every series
stopifnot(nrow(sides) == (length(mids) + 4) * 3 * length(bands) * n_series, !anyDuplicated(sides[, c("sex", "band", "period", "code")]))
sides <- sides %>% mutate(last_year = last_of(period), occurrence_data = status(last_year))
write_csv(sides %>% mutate(ages = band_label(band), cause = factor(words, cause_order)) %>%
            arrange(match(periods, c("three-year moving", "longer")), last_year, match(sex, c("men", "women", "persons")), match(band, names(bands)), cause) %>%
            transmute(periods, period, occurrence_data, sex, ages, cause, kind,
                      deaths_north_registered = deaths_north_r, deaths_north_occurred = deaths_north_o, deaths_south_registered = deaths_south_r, deaths_south_occurred = deaths_south_o,
                      points_registration = fx(points_r, 2), points_occurrence = fx(points_o, 2), points_difference = fx(points_o - points_r, 2),
                      share_registration = fx(share_r, 1), share_occurrence = fx(share_o, 1), share_difference = fx(share_o - share_r, 1),
                      rate_ratio_registration = fx(ratio_r, 4), rate_ratio_occurrence = fx(ratio_o, 4),
                      model_excess_registration = fx(model_excess_r, 2), model_lo_registration = fx(model_lo_r, 2), model_hi_registration = fx(model_hi_r, 2),
                      model_excess_occurrence = fx(model_excess_o, 2), model_lo_occurrence = fx(model_lo_o, 2), model_hi_occurrence = fx(model_hi_o, 2),
                      model_difference = fx(model_excess_o - model_excess_r, 2)),
          file.path(outdir, "occurrence_against_registration.csv"), na = "")
write_csv(by_year %>% mutate(cause = factor(unname(cause_words[code]), cause_order), ages = band_label(band)) %>%
            arrange(cause, match(area, dn$area), match(sex, names(sex_sets)), match(band, names(bands)), year) %>%
            transmute(cause, area, sex, ages, year, registered, occurred, backlog, backlog_days = fx(backlog_days, 1), backlog_measure),
          file.path(outdir, "registered_and_occurred_by_year.csv"), na = "")

# ---- 6. 2023-25 under three assumptions about the deaths still to be registered ----------------------------
last3 <- as.character(long_periods[["2023-25"]]); start <- as.character(min(long_periods[["2023-25"]]) - 1)
stopifnot(max(abs(apply(OCC[, , , , last3], 1:4, sum) - (apply(REG[, , , , last3], 1:4, sum) - BKL[, , , , start]))) == 0)      # deaths by occurrence = registered less the backlog at the start
excess_r <- both$registration$longer %>% filter(period == "2023-25") %>% select(sex, band, code, model_excess)
timing <- bind_rows(lapply(names(sex_sets), function(sx) bind_rows(lapply(names(bands), function(b) bind_rows(lapply(names(series_all), function(code) {
  reg <- apply(REG[c("North", "South"), sx, b, code, last3], 1, sum); bin <- BKL[c("North", "South"), sx, b, code, start]
  bind_rows(lapply(names(backlog_as_at), function(y) {
    in_y <- REG[c("North", "South"), sx, b, code, y]
    days <- ifelse(in_y > 0, 365.25 * BKL[c("North", "South"), sx, b, code, y] / in_y, NA)      # the backlog at the end of year y, in days of deaths; none where no death was registered in that year
    to_come <- days / 365.25 * reg / 3                   # the same number of days of the deaths of 2023-25
    data.frame(sex = sx, band = b, code, assumption = unname(backlog_as_at[y]), registered_north = reg[["North"]], registered_south = reg[["South"]],
               occurred_earlier_north = bin[["North"]], occurred_earlier_south = bin[["South"]], days_north = days[["North"]], days_south = days[["South"]],
               to_come_north = to_come[["North"]], to_come_south = to_come[["South"]])
  }))
})))))) %>% left_join(excess_r, by = c("sex", "band", "code")) %>%
  mutate(deaths_north = registered_north - occurred_earlier_north + to_come_north, deaths_south = registered_south - occurred_earlier_south + to_come_south,
         excess_assumed = 100 * ((1 + model_excess / 100) * (deaths_north / registered_north) / (deaths_south / registered_south) - 1),
         excess_assumed = ifelse(is.finite(excess_assumed), excess_assumed, NA))      # none where an area has no deaths
stopifnot(nrow(timing) == 3 * length(bands) * length(series_all) * length(backlog_as_at), !anyNA(timing$excess_assumed[timing$code == "ALL"]))
write_csv(timing %>% mutate(cause = factor(unname(cause_words[code]), cause_order), ages = band_label(band)) %>%
            arrange(match(sex, names(sex_sets)), match(band, names(bands)), cause, match(assumption, backlog_as_at)) %>%
            transmute(sex, ages, cause, registered_north, registered_south, occurred_before_2023_north = occurred_earlier_north, occurred_before_2023_south = occurred_earlier_south,
                      excess_by_registration_pct = fx(model_excess, 2), backlog_at_end_of_2025 = assumption, backlog_days_north = fx(days_north, 1), backlog_days_south = fx(days_south, 1),
                      still_to_register_north = fx(to_come_north, 1), still_to_register_south = fx(to_come_south, 1), deaths_north = fx(deaths_north, 1), deaths_south = fx(deaths_south, 1),
                      excess_pct = fx(excess_assumed, 2)),
          file.path(outdir, "registration_timing_2023_25.csv"), na = "")

# ---- 7. figures ------------------------------------------------------------------------------------------------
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
# the element it applies to, and the style sheet is removed (as in scripts 4 to 16).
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
basis_words <- c(registration = "Year of registration", occurrence = "Year of occurrence")

# 7a. The northern excess at ages 25-49 in points and its parts, on each tabulation, persons, three-year moving periods
panels_a <- c(ALL = "All causes", DRUG = "Drug-related", SUI = "Suicide", ALC = "Alcohol-related", ACC = "Accidents",
              CVD = "Cardiovascular", CANCER = "Cancer", RESP = "Respiratory", OTHER_DEM = "Other causes", HIV = "HIV")      # all causes, then the nine bands that script 10 draws at these ages
stopifnot(setequal(names(panels_a), c("ALL", drawn_25_49)))
d_a <- bind_rows(lapply(names(bases), function(bs) both[[bs]]$moving %>% mutate(basis = bs))) %>%
  filter(sex == "persons", band == "25-49", code %in% names(panels_a)) %>%
  mutate(panel = factor(panels_a[code], unname(panels_a)), Basis = factor(basis_words[basis], unname(basis_words)), last_year = mid_year + half)
parts_a <- d_a %>% group_by(basis, mid_year) %>% summarise(gap = sum(points[code != "ALL"]) - points[code == "ALL"], .groups = "drop")
stopifnot(nrow(d_a) == 2 * length(mids) * length(panels_a), max(abs(parts_a$gap)) < 1e-8)      # the nine panels of causes add up to the first panel
p_a <- ggplot(d_a %>% filter(basis == "registration" | last_year <= complete_to), aes(mid_year, points, colour = Basis)) + strip +
  geom_hline(yintercept = 0, colour = ref_col, linewidth = 0.4) +
  geom_line(data = d_a %>% filter(basis == "occurrence", last_year %in% (complete_to + 0:1)), linewidth = 0.45, linetype = "11", show.legend = FALSE) +
  geom_line(linewidth = 0.6) +
  geom_point(data = d_a %>% filter(basis == "occurrence", last_year == complete_to + 1), shape = 21, fill = "white", size = 1.6, stroke = 0.7, show.legend = FALSE) +
  facet_wrap(~ panel, ncol = 5, scales = "free_y") +
  scale_colour_manual(values = basis_cols, breaks = names(basis_cols)) + scale_x_continuous(breaks = c(1990, 2005, 2020)) + scale_y_continuous(labels = signed) +
  labs(x = NULL, y = paste0("Northern excess, % of the South", apos, "s\ndeath rate from all causes")) + base_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing.x = unit(0.3, "cm"), panel.spacing.y = unit(0.4, "cm"), legend.key.width = unit(0.9, "cm"))
save_fig(p_a, "excess_by_occurrence_25_49", 7.5, 4.3)

# 7b. The backlog in days at ages 25-49, persons, with London apart
panels_b <- c(ALL = "All causes", DRUG = "Drug-related", SUI = "Suicide", ACC = "Accidents", ALC = "Alcohol-related", CVD = "Cardiovascular")
d_b <- by_year %>% filter(sex == "persons", band == "25-49", code %in% names(panels_b), area != "South", year <= complete_to) %>%
  mutate(panel = factor(panels_b[code], unname(panels_b)), Area = factor(ifelse(area == "SouthXL", "South excluding London", area), names(area_cols)))
stopifnot(nrow(d_b) == 3 * length(panels_b) * (complete_to - 1980), !anyNA(d_b$backlog_days))
p_b <- ggplot(d_b, aes(year, backlog_days, colour = Area)) + strip + geom_line(linewidth = 0.6) +
  facet_wrap(~ panel, ncol = 3, scales = "free_y") + scale_colour_manual(values = area_cols) +
  scale_x_continuous(breaks = seq(1985, 2020, 10)) + scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Deaths not yet registered at the end of the year, in days of deaths") + base_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(0.45, "cm"), legend.key.width = unit(0.9, "cm"))
save_fig(p_b, "registration_backlog_25_49", 7.5, 4.4)

# 7c. The northern excess from the Poisson model by single year from 2001, all causes, persons, at ages 25-49 and under 75
panels_c <- c("25-49" = paste0("Ages 25", dash, "49"), "<75" = "Under 75")
d_c <- models %>% filter(n_years == 1, code == "ALL", sex == "persons", band %in% names(panels_c), last_year >= 2001, basis == "registration" | last_year <= complete_to + 1) %>%
  mutate(panel = factor(panels_c[band], unname(panels_c)), Basis = factor(basis_words[basis], unname(basis_words)), x = last_year + ifelse(basis == "registration", -0.17, 0.17),
         state = ifelse(basis == "occurrence" & last_year > complete_to, "nearly complete", "complete"))
stopifnot(nrow(d_c) == 2 * (25 + 23), !anyNA(d_c$model_lo))
p_c <- ggplot(d_c, aes(x, model_excess, colour = Basis)) + strip +
  geom_linerange(aes(ymin = model_lo, ymax = model_hi), linewidth = 0.45, show.legend = FALSE) +
  geom_point(aes(shape = state), fill = "white", size = 1.5, stroke = 0.7) +
  facet_wrap(~ panel, ncol = 2, scales = "free_y") + scale_colour_manual(values = basis_cols, breaks = names(basis_cols)) + scale_shape_manual(values = c("complete" = 16, "nearly complete" = 21), guide = "none") +
  scale_x_continuous(breaks = seq(2001, 2025, 4)) + scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Northern excess in the death rate, %") + base_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(0.6, "cm"))
save_fig(p_c, "excess_by_single_year", 7.5, 3.4)

# ---- 8. captions, as text ---------------------------------------------------------------------------------------
src <- "Sources: ONS death registrations by year of registration and by year of occurrence (extracts of December 2026), in which each death is counted in one cause group; ONS mid-year population estimates."
incomplete <- paste0("Deaths registered after 2025 are in neither tabulation, so periods of occurrence that end after ", complete_to, " are incomplete.")
captions <- c(
  "excess_by_occurrence_25_49",
  paste0("The northern excess at ages 25", dash, "49 and its parts, by year of registration and by year of occurrence. Persons; three-year moving periods, 1981", dash, "83 to 2023", dash,
         "25, drawn at their middle year. The first panel gives the gap between the North", apos, "s and the South", apos, "s death rates from all causes, directly age-standardised",
         " to the 2013 European Standard Population, as a percentage of the South", apos, "s rate; each of the others gives the gap from one group of causes as a percentage of the same",
         " rate, so the nine panels of causes add up to the first. Vertical scales differ between panels. ", incomplete, " The line by occurrence therefore stops at 2020", dash,
         "22; the open circle is 2021", dash, "23, in which deaths that occurred in 2023 had at least two years to be registered. Other causes are diabetes, dementia, digestive disease,",
         " other mental, behavioural and neurological conditions, genitourinary disease, ill-defined causes, other external causes, COVID-19 and all other causes. The grey strip marks",
         " 2020", dash, "22. The South includes London."),
  "",
  "registration_backlog_25_49",
  paste0("Deaths at ages 25", dash, "49 that had occurred but were not yet registered at the end of each year, 1981", dash, complete_to, ", in days of deaths: 365.25 times their",
         " number, divided by the deaths registered in the year. Persons; North, the South excluding London, and London. The number is the deaths registered from 1981 that occurred",
         " earlier, plus the deaths that occurred from 1981 to the end of the year, minus those registered in the same years; it is exact for deaths registered by the end of 2025.",
         " If deaths and delays were steady it would be the mean time from death to registration. Later years are not drawn: deaths still unregistered at the end of 2025 are missing",
         " from them. Vertical scales differ between panels. The grey strip marks 2020", dash, "22."),
  "",
  "excess_by_single_year",
  paste0("The northern excess from all causes by single year, 2001", dash, "2025, by year of registration and by year of occurrence, at ages 25", dash, "49 and under 75. Persons.",
         " Percentage by which the death rate in the North exceeds the South", apos, "s, from the Poisson model of the 2026 paper (deaths on area, five-year age group and sex, with log",
         " population as offset); lines are 95% confidence intervals. ", incomplete, " By occurrence, 2023 is drawn as an open circle (deaths had at least two years to be registered)",
         " and 2024 and 2025 are not drawn. Vertical scales differ between panels. The grey strip marks 2020", dash, "22. The South includes London."),
  "", src)
writeLines(enc2utf8(captions), file.path(outdir, "year_of_occurrence_captions.txt"), useBytes = TRUE)

# ---- 9. summary ------------------------------------------------------------------------------------------------
width_before <- options(width = 220)
show <- function(d) print(as.data.frame(d), row.names = FALSE)
ci <- function(v, lo, hi, d = 1) ifelse(is.na(v), "", sprintf(paste0("%.", d, "f (%.", d, "f to %.", d, "f)"), v, lo, hi))
cat("\nYear of occurrence against year of registration, written to", normalizePath(outdir), "\n")
cat(sprintf("Deaths registered 1981-2025: %s; of these, occurred 1981-2025: %s; occurred before 1981: %s\n", format(sum(Dr[c("North", "South"), , , , ]), big.mark = ","),
            format(sum(Do[c("North", "South"), , , , ]), big.mark = ","), format(sum(b0[c("North", "South"), , , ]), big.mark = ",")))
cat("In no cause, area, sex and age group are there more deaths by occurrence than by registration, and the backlog is never negative.\n")
if (!is.null(versus10)) cat("By registration, every number equals that of script 10 (", sum(versus10), " differences in its two tables).\n", sep = "") else
  cat("Script 10's tables were not found, so the results by registration were not compared with them.\n")
if (unfitted > 0) cat("Poisson models not fitted because one area had no deaths:", unfitted, "\n")
cat("\nDeaths by occurrence as a percentage of deaths registered in the same year, ages 25-49, persons:\n")
show(by_year %>% filter(sex == "persons", band == "25-49", area %in% c("North", "South"), code %in% c("ALL", "DRUG", "SUI", "ACC"), year >= 2019) %>%
       transmute(cause = factor(unname(cause_words[code]), cause_order), area, year, v = sprintf("%.1f", 100 * occurred / registered)) %>% arrange(cause, area) %>% pivot_wider(names_from = year, values_from = v))
cat("\nBacklog at the end of the year in days of deaths, ages 25-49, persons (2023 is understated):\n")
show(by_year %>% filter(sex == "persons", band == "25-49", area %in% c("North", "South", "London"), code %in% c("ALL", "DRUG", "SUI", "ACC"), year %in% c(1990, 2000, 2010, 2015, 2019:2023)) %>%
       transmute(cause = factor(unname(cause_words[code]), cause_order), area, year, v = sprintf("%.0f", backlog_days)) %>% arrange(cause, match(area, dn$area)) %>% pivot_wider(names_from = year, values_from = v))
cat("\nNorthern excess from the Poisson model, ages 25-49, persons, % (95% interval): the six longer periods\n")
show(sides %>% filter(periods == "longer", sex == "persons", band == "25-49", code %in% c("ALL", "DRUG", "SUI", "ALC", "ACC", "CVD")) %>%
       transmute(cause = factor(words, cause_order), period = factor(period, names(long_periods)), occurrence_data, registration = ci(model_excess_r, model_lo_r, model_hi_r), occurrence = ci(model_excess_o, model_lo_o, model_hi_o),
                 difference = sprintf("%.1f", model_excess_o - model_excess_r)) %>% arrange(cause, period))
cat("\nThe same for three-year periods from 2016-18, all causes and drug-related deaths\n")
show(models %>% filter(n_years == 3, last_year >= 2018, sex == "persons", band == "25-49", code %in% c("ALL", "DRUG")) %>%
       transmute(cause = factor(unname(cause_words[code]), cause_order), period, basis, v = ci(model_excess, model_lo, model_hi)) %>% pivot_wider(names_from = basis, values_from = v) %>% arrange(cause))
cat("\nShare of the gap at ages 25-49, %, by sex, in 2020-22 (complete by occurrence)\n")
show(sides %>% filter(period == "2020-22", band == "25-49", sex != "persons", code %in% c("DAS", "DRUG", "ALC", "SUI", "CVD", "CANCER", "RESP", "ACC", "OTHER_DEM")) %>%
       transmute(cause = factor(words, cause_order), sex, registration = ci(share_r, share_lo_r, share_hi_r), occurrence = ci(share_o, share_lo_o, share_hi_o)) %>% arrange(sex, cause))
cat("\n2023-25, ages 25-49, persons: the northern excess under three assumptions about the deaths still to be registered, %\n")
show(timing %>% filter(sex == "persons", band == "25-49", code %in% c("ALL", "DRUG", "SUI", "DAS")) %>%
       transmute(cause = factor(unname(cause_words[code]), cause_order), by_registration = sprintf("%.1f", model_excess), backlog_at_end_of_2025 = assumption,
                 days_north = sprintf("%.0f", days_north), days_south = sprintf("%.0f", days_south), excess = sprintf("%.1f", excess_assumed)) %>% arrange(cause))
options(width_before)
