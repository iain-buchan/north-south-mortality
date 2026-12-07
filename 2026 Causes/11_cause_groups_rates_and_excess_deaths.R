# =====================================================================
# North-South divide in English mortality by cause of death, 1981-2025
# Script 11 of 15: death rates, rate ratios and excess deaths on the cause groups that count each death once,
#                 for ages 25-44 and each five-year age group as well as the wider bands, with London apart
#
# Iain Buchan, 3 Dec 2026. Exploratory work in progress; not peer reviewed.
#
# Why
#   Script 10 divides the northern excess among the 18 cause groups of the December 2026 ONS extract.
#   This script gives the measures of the 2018 paper for the same groups: deaths, death rates, rate
#   ratios and numbers of excess deaths, by cause, sex and age, with ages 25-44 for continuity with
#   that paper. It sets London apart from the rest of the South. It also writes the deaths and
#   populations of every cell in the layout that scripts 12 to 14 read.
#
# Areas        North; South (the rest of the South plus London, as in the papers); SouthXL (the South
#              excluding London); London.
# Comparisons  N_vs_S, N_vs_SXL, N_vs_L, L_vs_SXL: the first-named area is 'A', the second 'B'.
# Causes       All causes, the 18 cause groups (their codes are in the header of script 10), and the
#              groups taken together as in script 10.
# Ages         0-24, 1-24 (which leaves out deaths in the first year of life, whose causes are poorly
#              certified), 25-44, 25-49, 50-74, 75 and over, under 75, all ages, and each five-year age
#              group from 25-29 to 45-49.
# Periods      three-year moving periods, 1981-83 to 2023-25, and the six longer periods of script 10,
#              for North v South; the longer periods and 2014-16 for the comparisons with London.
#
# What it gives for each period, comparison, sex, age band and cause
#   Deaths and person-years in A and B, pooled over the period.
#   Death rates per 100,000 a year, directly standardised to the 2013 European Standard Population within
#   the band (the weights of the age groups in the band). Persons pool the sexes within each age group.
#   Rate ratio: a Poisson model of deaths on area, five-year age group and, for persons, sex, with log
#   person-years as offset: the model of the 2026 paper, as in script 10. Wald 95% interval. An age
#   group or a sex with no deaths in either area is left out; no ratio where one area has no deaths.
#   Excess deaths in A, in two ways:
#     observed minus expected  the deaths in A minus those expected at B's rates in each age group and
#                              sex. This measure adds up across cause groups. Its 95% interval comes
#                              from Poisson variances, with populations taken as fixed.
#     as in the 2018 paper     deaths in A x (1 - 1 / rate ratio), with the limits of the rate ratio.
#                              This does not add up exactly across cause groups.
#   Each cause's share of the excess deaths from all causes (observed minus expected).
#   Annual standardised rates are written as well, for every area.
#
# Checks made when the script runs
#   The workbook: its shape, and the 18 groups against all causes in every cell (as script 10).
#   South = South excluding London + London in every cell.
#   Observed minus expected deaths add up across the 18 groups to those from all causes.
#   The rate ratio is checked against glm() in a sample of cells and, if script 10 has been run,
#   against its Poisson estimates for the six longer periods.
#
# Data (in ./data)
#   deathsnorthsouthlondon1981to2025causegroups.xlsx   ONS extract of December 2026 (saved without its password)
#   nomis_pop_nsl_1981_2025.csv                        ONS mid-year population estimates
#
# Outputs (written to ./output/cause_groups_rates)
#   cell_level_deaths_pop.csv              deaths and population for every cause, area, sex, age group and year
#   rates_by_year.csv                      annual standardised rates by cause, area, sex and age band
#   rate_ratios_and_excess_deaths.csv      every measure above
#
# Needs: readxl, dplyr (1.1.0 or later), tidyr, readr (installed automatically if absent). About two minutes.
# =====================================================================

pkgs <- c("readxl", "dplyr", "tidyr", "readr")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
stopifnot(packageVersion("dplyr") >= "1.1.0")

# ---- configuration ---------------------------------------------------
ext_file    <- file.path("data", "deathsnorthsouthlondon1981to2025causegroups.xlsx")
pop_file    <- file.path("data", "nomis_pop_nsl_1981_2025.csv")
in_script10 <- file.path("output", "cause_groups", "excess_by_cause_group_periods.csv")      # compared if present
outdir      <- file.path("output", "cause_groups_rates")
years <- 1981:2025
ages  <- c("<1", "01-04", "05-09", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49",
           "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85+")
esp   <- c(1000, 4000, 5500, 5500, 5500, 6000, 6000, 6500, 7000, 7000, 7000, 7000, 6500, 6000, 5500, 5000, 4000, 2500, 2500)      # 2013 European Standard Population
band4 <- rep(c("0-24", "25-49", "50-74", "75+"), c(6, 5, 5, 3))                                # the four bands of script 1, for the cell-level file
wide  <- list("0-24" = 1:6, "1-24" = 2:6, "25-44" = 7:10, "25-49" = 7:11, "50-74" = 12:16, "75+" = 17:19, "<75" = 1:16, "All ages" = 1:19)      # 1-24 leaves out the first year of life
bands <- c(wide, list("25-29" = 7, "30-34" = 8, "35-39" = 9, "40-44" = 10, "45-49" = 11))      # then the five-year age groups from 25 to 49
half  <- 1                                               # years either side of the middle year: three-year moving periods
mids  <- 1982:2024
long_periods <- list("1981-90" = 1981:1990, "1991-2000" = 1991:2000, "2001-10" = 2001:2010, "2011-19" = 2011:2019, "2020-22" = 2020:2022, "2023-25" = 2023:2025)
london_periods <- c(names(long_periods), "2014-16")      # the periods for the comparisons with London; 2014-16 is the last period of the 2018 paper
apos <- intToUtf8(8217)

groups <- c(                                             # code = the label in the workbook's 'Data' sheet (as script 10)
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
series <- c(list(ALL = names(groups)), as.list(setNames(names(groups), names(groups))), sets)
kinds  <- c("all", rep("group", length(groups)), rep("groups together", length(sets)))
cause_words <- c(ALL = "All causes", groups, CANCER = "Cancer", OTHER = "Other causes", OTHER_DEM = "Other causes with dementia", OTHER2018 = "Causes not named in the 2018 paper",
                 DAS = "Drug-related, alcohol-related and suicide together", NOT_HIV = "All causes other than HIV")
cause_words[c("DEMENTIA", "MENT_NEURO", "ILLDEF")] <- c(paste0("Dementia and Alzheimer", apos, "s disease"), "Other mental, behavioural and neurological",
                                                         "Symptoms, signs and ill-defined causes")
area_parts  <- list(North = "North", SouthXL = "South", London = "London", South = c("South", "London"))      # in the workbook 'South' means the South excluding London
comparisons <- list(N_vs_S = c("North", "South"), N_vs_SXL = c("North", "SouthXL"), N_vs_L = c("North", "London"), L_vs_SXL = c("London", "SouthXL"))
few <- 20                                                # a rate ratio from fewer deaths than this, in the two areas together, is flagged

for (f in c(ext_file, pop_file))
  if (!file.exists(f)) stop("Cannot find '", f, "' from ", getwd(), " - setwd() to the '2026 Causes' folder.")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
span <- function(from, to) ifelse(from %/% 100 == to %/% 100, sprintf("%d-%02d", from, to %% 100), sprintf("%d-%d", from, to))      # 2023-25, 1999-2001
moving  <- setNames(lapply(mids, function(m) (m - half):(m + half)), span(mids - half, mids + half))
periods <- c(moving, long_periods[!names(long_periods) %in% names(moving)])                    # 2020-22 and 2023-25 are in both
stopifnot(!anyDuplicated(names(periods)), all(london_periods %in% names(periods)),
          identical(moving[["2020-22"]], long_periods[["2020-22"]]), identical(moving[["2023-25"]], long_periods[["2023-25"]]))
z975 <- qnorm(0.975)
fx <- function(v, d) ifelse(is.na(v), NA_character_, formatC(round(v, d) + 0, format = "f", digits = d))      # numbers for the files, as text with fixed decimals: no 1e-04 and no -0

# ---- 1. deaths and populations -------------------------------------------------------------------
raw <- read_excel(ext_file, sheet = "Data")
stopifnot(identical(names(raw), c("Cause", "RegionGroup", "Sex", "Agegroup", as.character(years))))
raw <- raw %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "deaths") %>%
  transmute(cause = Cause, region = RegionGroup, sex = unname(c(Male = "M", Female = "F")[Sex]), age = Agegroup, year = as.integer(year), deaths = as.numeric(deaths))
stopifnot(nrow(raw) == 2262 * 45, !anyNA(raw), all(raw$age %in% ages), setequal(raw$region, c("North", "South", "London")),
          setequal(raw$cause, c("All causes", "Obesity", groups)), all(raw$deaths >= 0), all(raw$deaths == round(raw$deaths)),
          !any(duplicated(raw[, c("cause", "region", "sex", "age", "year")])))
x3 <- expand_grid(cause = c("All causes", unname(groups)), region = c("North", "South", "London"), sex = c("M", "F"), age = ages, year = years) %>%
  left_join(raw, by = c("cause", "region", "sex", "age", "year"))
# The only cells absent from the workbook are suicides below age 10, which ONS does not produce: set to zero.
absent <- filter(x3, is.na(deaths))
stopifnot(all(absent$cause == "Suicide"), setequal(absent$age, ages[1:3]), nrow(absent) == 3 * 2 * 3 * length(years))
x3$deaths[is.na(x3$deaths)] <- 0
x3$code <- ifelse(x3$cause == "All causes", "ALL", names(groups)[match(x3$cause, groups)])
pop <- read_csv(pop_file, show_col_types = FALSE) %>% pivot_longer(all_of(as.character(years)), names_to = "year", values_to = "pop") %>%
  transmute(region = area, sex, age = ages[age], year = as.integer(year), pop = as.numeric(pop))
stopifnot(nrow(pop) == 3 * 2 * 19 * length(years), !anyNA(pop), all(pop$pop > 0), setequal(pop$region, c("North", "South", "London")))

dn <- list(area = names(area_parts), sex = c("M", "F"), age = ages, cause = names(groups), year = as.character(years))
D <- array(0, lengths(dn), dn); P <- array(0, lengths(dn[-4]), dn[-4]); A <- P      # deaths by cause group, populations, and deaths from all causes
for (a in names(area_parts)) {
  g <- x3 %>% filter(region %in% area_parts[[a]]) %>% group_by(code, sex, age, year) %>% summarise(deaths = sum(deaths), n = n(), .groups = "drop")
  q <- pop %>% filter(region %in% area_parts[[a]]) %>% group_by(sex, age, year) %>% summarise(pop = sum(pop), n = n(), .groups = "drop")
  stopifnot(all(g$n == length(area_parts[[a]])), all(q$n == length(area_parts[[a]])))
  gg <- g[g$code != "ALL", ]; ga <- g[g$code == "ALL", ]
  D[cbind(match(a, dn$area), match(gg$sex, dn$sex), match(gg$age, ages), match(gg$code, names(groups)), match(gg$year, years))] <- gg$deaths
  A[cbind(match(a, dn$area), match(ga$sex, dn$sex), match(ga$age, ages), match(ga$year, years))] <- ga$deaths
  P[cbind(match(a, dn$area), match(q$sex, dn$sex), match(q$age, ages), match(q$year, years))] <- q$pop
}
stopifnot(all(apply(D, c(1, 2, 3, 5), sum) == A),                                              # the 18 groups add up to all causes in every cell
          all(D["South", , , , ] == D["SouthXL", , , , ] + D["London", , , , ]), all(P["South", , , ] == P["SouthXL", , , ] + P["London", , , ]), all(P > 0))

# every cell, in the layout of script 1's file: one row for each cause, area, sex, age group and year
cells <- bind_rows(
  as.data.frame.table(A, responseName = "deaths", stringsAsFactors = FALSE) %>% mutate(cause = "ALL"),
  as.data.frame.table(D, responseName = "deaths", stringsAsFactors = FALSE)) %>%
  mutate(year = as.integer(year)) %>%
  left_join(as.data.frame.table(P, responseName = "pop", stringsAsFactors = FALSE) %>% mutate(year = as.integer(year)), by = c("area", "sex", "age", "year")) %>%
  mutate(agecat = match(age, ages), w = esp[agecat], band = band4[agecat], cause = factor(unname(cause_words[cause]), unname(cause_words[c("ALL", names(groups))])),
         area = factor(area, names(area_parts))) %>%
  arrange(cause, area, desc(sex), agecat, year) %>% transmute(cause, area, sex, age, year, deaths, pop, w, band)
stopifnot(nrow(cells) == 19 * 4 * 2 * 19 * length(years), !anyNA(cells))
write_csv(cells, file.path(outdir, "cell_level_deaths_pop.csv"))

# ---- 2. standardised rates and the Poisson model ---------------------------------------------------
sex_sets <- list(men = "M", women = "F", persons = c("M", "F"))
std_rate <- function(d, p, idx) {                        # d, p: deaths and person-years by age group; rate per 100,000 with its standard error
  w <- esp[idx] / sum(esp[idx])
  c(1e5 * sum(w * d[idx] / p[idx]), 1e5 * sqrt(sum(w^2 * d[idx] / p[idx]^2)))
}
# Rate ratio A:B from a Poisson model of deaths on area, age group and sex, with log person-years as offset.
# dA, dB, pA, pB: sex (rows) by age group (columns). glm.fit() stops when the deviance has settled; three further
# steps of the same iteration make the estimate and its standard error exact to rounding (as in script 1).
rate_ratio <- function(dA, dB, pA, pB) {
  if (sum(dA) == 0 || sum(dB) == 0) return(c(NA_real_, NA_real_, NA_real_))
  ka <- colSums(dA + dB) > 0; ks <- rowSums(dA + dB) > 0                                       # an age group or a sex with no deaths in either area carries no information
  dA <- dA[ks, ka, drop = FALSE]; dB <- dB[ks, ka, drop = FALSE]; pA <- pA[ks, ka, drop = FALSE]; pB <- pB[ks, ka, drop = FALSE]
  ns <- nrow(dA); na <- ncol(dA); sx <- rep(seq_len(ns), na); ag <- rep(seq_len(na), each = ns)      # the order of as.vector() on a sex-by-age matrix
  X1 <- cbind(1, if (na > 1) vapply(2:na, function(k) as.numeric(ag == k), numeric(ns * na)), if (ns > 1) as.numeric(sx == 2))
  X  <- rbind(cbind(X1, 1), cbind(X1, 0)); k <- ncol(X)                                        # area A is the last column
  y  <- c(as.vector(dA), as.vector(dB)); off <- log(c(as.vector(pA), as.vector(pB)))
  f  <- glm.fit(X, y, offset = off, family = poisson(), control = glm.control(epsilon = 1e-10, maxit = 100))
  stopifnot(f$converged, f$rank == k)
  b <- f$coefficients
  for (i in 1:3) { eta <- drop(X %*% b); mu <- exp(eta + off); wf <- lm.wfit(X, eta + (y - mu) / mu, mu); b <- wf$coefficients }
  stopifnot(wf$rank == k, all(wf$qr$pivot == seq_len(k)))
  se <- sqrt(chol2inv(wf$qr$qr[seq_len(k), seq_len(k), drop = FALSE])[k, k])
  unname(exp(b[k] + c(0, -1, 1) * z975 * se))
}

# annual standardised rates, for every area
by_year <- bind_rows(lapply(seq_along(years), function(yi) bind_rows(lapply(dn$area, function(a) bind_rows(lapply(names(sex_sets), function(sx) {
  s <- sex_sets[[sx]]
  p <- apply(P[a, s, , yi, drop = FALSE], 3, sum)                                                # person-years by age group
  bind_rows(lapply(names(series), function(code) {
    d <- apply(D[a, s, , series[[code]], yi, drop = FALSE], 3, sum)
    r <- vapply(wide, function(idx) c(std_rate(d, p, idx), sum(d[idx])), numeric(3))
    data.frame(code, area = a, sex = sx, year = years[yi], band = names(wide), deaths = r[3, ], rate = r[1, ], se = r[2, ], row.names = NULL)
  }))
}))))))
stopifnot(nrow(by_year) == length(years) * 4 * 3 * length(series) * length(wide), !anyNA(by_year))
band_label <- function(b) ifelse(b == "75+", "75 and over", ifelse(b == "<75", "under 75", ifelse(b == "All ages", "all ages", b)))
cause_order <- unname(cause_words[names(series)])
write_csv(by_year %>% mutate(cause = factor(unname(cause_words[code]), cause_order)) %>%
            arrange(cause, match(area, dn$area), match(sex, names(sex_sets)), match(band, names(bands)), year) %>%
            transmute(cause, area, sex, ages = band_label(band), year, deaths, lo = pmax(0, rate - z975 * se), hi = rate + z975 * se, rate = fx(rate, 4), rate_lo = fx(lo, 4), rate_hi = fx(hi, 4)) %>%
            select(-lo, -hi),
          file.path(outdir, "rates_by_year.csv"))

# ---- 3. every measure, for one period and one comparison -------------------------------------------
measure <- function(pname, cname) {
  yi <- match(periods[[pname]], years); a1 <- comparisons[[cname]][1]; a2 <- comparisons[[cname]][2]
  dA <- apply(D[a1, , , , yi, drop = FALSE], 2:4, sum); dB <- apply(D[a2, , , , yi, drop = FALSE], 2:4, sum)      # sex x age group x cause group, pooled over the period
  pA <- apply(P[a1, , , yi, drop = FALSE], 2:3, sum);   pB <- apply(P[a2, , , yi, drop = FALSE], 2:3, sum)        # person-years, sex x age group
  bind_rows(lapply(seq_along(series), function(j) {
    sA <- apply(dA[, , series[[j]], drop = FALSE], 1:2, sum); sB <- apply(dB[, , series[[j]], drop = FALSE], 1:2, sum)
    expd <- pA * sB / pB                                 # expected in A at B's rates in each sex and age group
    vr   <- sA + (pA / pB)^2 * sB                        # Poisson variance of observed minus expected
    bind_rows(lapply(names(sex_sets), function(sx) {
      s <- sex_sets[[sx]]
      out <- t(vapply(bands, function(idx) {
        rr <- rate_ratio(sA[s, idx, drop = FALSE], sB[s, idx, drop = FALSE], pA[s, idx, drop = FALSE], pB[s, idx, drop = FALSE])
        ra <- std_rate(colSums(sA[s, , drop = FALSE]), colSums(pA[s, , drop = FALSE]), idx); rb <- std_rate(colSums(sB[s, , drop = FALSE]), colSums(pB[s, , drop = FALSE]), idx)
        c(deaths_A = sum(sA[s, idx]), deaths_B = sum(sB[s, idx]), py_A = sum(pA[s, idx]), py_B = sum(pB[s, idx]), rate_A = ra[1], se_A = ra[2], rate_B = rb[1], se_B = rb[2],
          rr = rr[1], rr_lo = rr[2], rr_hi = rr[3], expected = sum(expd[s, idx]), excess_var = sum(vr[s, idx]))
      }, numeric(13)))
      data.frame(code = names(series)[j], kind = kinds[j], sex = sx, band = names(bands), out, row.names = NULL)
    }))
  })) %>% mutate(period = pname, comparison = cname, area_A = a1, area_B = a2, n_years = length(yi))
}
todo <- rbind(data.frame(period = names(periods), comparison = "N_vs_S"),
              expand.grid(period = london_periods, comparison = names(comparisons)[-1], stringsAsFactors = FALSE))
res <- bind_rows(lapply(seq_len(nrow(todo)), function(i) measure(todo$period[i], todo$comparison[i]))) %>%
  mutate(excess = deaths_A - expected, excess_lo = excess - z975 * sqrt(excess_var), excess_hi = excess + z975 * sqrt(excess_var),
         excess_2018 = deaths_A * (1 - 1 / rr), excess_2018_lo = deaths_A * (1 - 1 / rr_lo), excess_2018_hi = deaths_A * (1 - 1 / rr_hi),
         few_deaths = deaths_A + deaths_B < few) %>%
  group_by(period, comparison, sex, band) %>% mutate(share_of_excess = 100 * excess / excess[code == "ALL"]) %>% ungroup()

# ---- 4. checks ---------------------------------------------------------------------------------------
stopifnot(nrow(res) == nrow(todo) * length(series) * 3 * length(bands), !anyNA(res[, c("deaths_A", "deaths_B", "rate_A", "rate_B", "expected", "excess")]),
          all(is.na(res$rr) == (res$deaths_A == 0 | res$deaths_B == 0)))
add <- res %>% group_by(period, comparison, sex, band) %>% summarise(gap = sum(excess[kind == "group"]) - excess[code == "ALL"], .groups = "drop")
stopifnot(max(abs(add$gap)) < 1e-6)                      # observed minus expected adds up across the 18 groups
# the rate ratio against glm(), in a sample of cells of every size
set.seed(1); sample_rows <- sample(which(!is.na(res$rr)), 60)
glm_check <- vapply(sample_rows, function(i) {
  r <- res[i, ]; yi <- match(periods[[r$period]], years); s <- sex_sets[[r$sex]]; idx <- bands[[r$band]]; m <- series[[r$code]]
  d <- bind_rows(lapply(c(r$area_A, r$area_B), function(a) expand.grid(sex = s, agecat = idx, stringsAsFactors = FALSE) %>%
                          mutate(deaths = mapply(function(sx, ag) sum(D[a, sx, ag, m, yi]), sex, agecat), py = mapply(function(sx, ag) sum(P[a, sx, ag, yi]), sex, agecat), x = as.numeric(a == r$area_A))))
  d <- d[d$agecat %in% d$agecat[d$deaths > 0] & d$sex %in% d$sex[d$deaths > 0], ]
  tm <- c("x", if (n_distinct(d$agecat) > 1) "factor(agecat)", if (n_distinct(d$sex) > 1) "sex")
  g <- glm(reformulate(tm, "deaths"), family = poisson, offset = log(py), data = d, control = glm.control(epsilon = 1e-10, maxit = 100))
  stopifnot(g$converged)
  b <- coef(g)[["x"]]; se <- sqrt(vcov(g)["x", "x"])
  max(abs(log(c(r$rr, r$rr_lo, r$rr_hi)) - (b + c(0, -1, 1) * z975 * se)))
}, numeric(1))
stopifnot(max(glm_check) < 1e-6)
# against the Poisson estimates of script 10, where it has been run: the six longer periods, North v South
versus10 <- NULL
if (file.exists(in_script10)) {
  s10 <- read_csv(in_script10, show_col_types = FALSE) %>% transmute(sex, ages, period, cause, model_excess_pct, model_lo, model_hi)
  versus10 <- res %>% filter(comparison == "N_vs_S", period %in% names(long_periods)) %>% mutate(ages = band_label(band), cause = unname(cause_words[code])) %>%
    inner_join(s10, by = c("sex", "ages", "period", "cause")) %>%
    mutate(d = pmax(abs(100 * (rr - 1) - model_excess_pct), abs(100 * (rr_lo - 1) - model_lo), abs(100 * (rr_hi - 1) - model_hi)))
  stopifnot(nrow(versus10) >= 6 * 3 * 6 * length(series), all(is.na(versus10$rr) == is.na(versus10$model_excess_pct)),
            all(versus10$d < 0.005001 + 1e-9 * abs(versus10$model_hi), na.rm = TRUE))             # script 10 writes two decimals: the two agree to rounding
}

# ---- 5. the numbers -----------------------------------------------------------------------------------
write_csv(res %>% mutate(cause = factor(unname(cause_words[code]), cause_order), ages = band_label(band)) %>%
            arrange(match(comparison, names(comparisons)), match(period, names(periods)), match(sex, names(sex_sets)), match(band, names(bands)), cause) %>%
            transmute(comparison, area_A, area_B, period, n_years, sex, ages, cause, kind, deaths_A, deaths_B, person_years_A = round(py_A), person_years_B = round(py_B),
                      rate_A_lo = fx(pmax(0, rate_A - z975 * se_A), 4), rate_A_hi = fx(rate_A + z975 * se_A, 4), rate_A = fx(rate_A, 4),
                      rate_B_lo = fx(pmax(0, rate_B - z975 * se_B), 4), rate_B_hi = fx(rate_B + z975 * se_B, 4), rate_B = fx(rate_B, 4),
                      rate_ratio = fx(rr, 4), rr_lo = fx(rr_lo, 4), rr_hi = fx(rr_hi, 4), few_deaths,
                      expected_A = fx(expected, 1), excess_deaths = fx(excess, 1), excess_lo = fx(excess_lo, 1), excess_hi = fx(excess_hi, 1),
                      excess_per_year = fx(excess / n_years, 1), share_of_excess_pct = fx(share_of_excess, 1),
                      excess_as_2018 = fx(excess_2018, 1), excess_as_2018_lo = fx(excess_2018_lo, 1), excess_as_2018_hi = fx(excess_2018_hi, 1)) %>%
            relocate(rate_A, .before = rate_A_lo) %>% relocate(rate_B, .before = rate_B_lo),
          file.path(outdir, "rate_ratios_and_excess_deaths.csv"), na = "")

# ---- 6. summary ---------------------------------------------------------------------------------------
width_before <- options(width = 220)
cat("\nRates, rate ratios and excess deaths on the 18 cause groups, written to", normalizePath(outdir), "\n")
cat(sprintf("Rate ratios estimated: %s of %s; from fewer than %d deaths: %s. Against glm() in %d cells: largest difference in the log ratio or its limits %.1e\n",
            format(sum(!is.na(res$rr)), big.mark = ","), format(nrow(res), big.mark = ","), few, format(sum(res$few_deaths & !is.na(res$rr)), big.mark = ","), length(glm_check), max(glm_check)))
if (!is.null(versus10)) cat(sprintf("Against the Poisson estimates of script 10 (%s rows): largest difference %.4f percentage points (script 10 writes two decimals)\n",
                                    format(sum(!is.na(versus10$d)), big.mark = ","), max(versus10$d, na.rm = TRUE)))
show <- function(d) print(as.data.frame(d), row.names = FALSE)
ci <- function(v, lo, hi, d = 2) ifelse(is.na(v), "", sprintf(paste0("%.", d, "f (%.", d, "f to %.", d, "f)"), v, lo, hi))
whole <- function(v, lo, hi) sprintf("%s (%s to %s)", format(round(v), big.mark = ","), format(round(lo), big.mark = ","), format(round(hi), big.mark = ","))
pick <- c("ALL", "CVD", "ALC", "DRUG", "SUI", "ACC", "CANCER", "RESP", "OTHER2018")
cat("\nAges 25-44, persons, North v South: rate ratio (95% interval) in the last period of the 2018 paper and now\n")
show(res %>% filter(comparison == "N_vs_S", band == "25-44", sex == "persons", period %in% c("2014-16", "2023-25"), code %in% pick) %>%
       transmute(cause = factor(unname(cause_words[code]), unname(cause_words[pick])), period, rate_ratio = ci(rr, rr_lo, rr_hi)) %>% arrange(cause) %>% pivot_wider(names_from = period, values_from = rate_ratio))
cat("\nExcess deaths in the North from all causes over three years, by sex: observed minus expected, and as in the 2018 paper (95% intervals)\n")
show(res %>% filter(comparison == "N_vs_S", band %in% c("25-44", "25-49"), sex != "persons", period %in% c("2014-16", "2023-25"), code == "ALL") %>%
       transmute(ages = band, sex, period, deaths_North = format(deaths_A, big.mark = ","), observed_minus_expected = whole(excess, excess_lo, excess_hi), as_2018 = whole(excess_2018, excess_2018_lo, excess_2018_hi)))
cat("\nAges 25-49, 2023-25, North v South: excess deaths over the three years by cause (observed minus expected) and share of the excess, %\n")
show(res %>% filter(comparison == "N_vs_S", band == "25-49", period == "2023-25", code %in% c("ALL", "CVD", "RESP", "CANCER", "OTHER_DEM", "HIV", "ALC", "DRUG", "SUI", "ACC")) %>%
       transmute(cause = factor(unname(cause_words[code]), cause_order), sex, v = sprintf("%s (%.0f%%)", format(round(excess) + 0, big.mark = ","), round(share_of_excess) + 0)) %>% arrange(cause) %>% pivot_wider(names_from = sex, values_from = v))
cat("\nLondon: rate ratios from all causes (95% interval), persons\n")
show(res %>% filter(comparison != "N_vs_S", band %in% c("25-44", "25-49", "<75", "All ages"), sex == "persons", period %in% c("2014-16", "2023-25"), code == "ALL") %>%
       transmute(comparison, ages = band_label(band), period, rate_ratio = ci(rr, rr_lo, rr_hi)) %>% pivot_wider(names_from = period, values_from = rate_ratio))
options(width_before)
