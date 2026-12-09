# =====================================================================
# North-South divide in English mortality by cause of death, 1981-2025
# Script 15 of 16: four further charts on the cause groups that count each death once - death rates by area
#                 at ages 25-49, the birth cohorts of script 14 with suicide added, rate ratios at ages 25-49
#                 and 50-74, and the life expectancy gap from each of the 18 cause groups
#
# Iain Buchan, 7 Dec 2026. Exploratory work in progress; not peer reviewed.
#
# Why
#   Scripts 10 to 14 give the northern excess as ratios and as shares of a gap. Four questions need
#   charts of their own. Has the divide at ages 25-49 widened because death rates rose in the North
#   or because they fell faster in the South, and where does London stand? Does the excess in suicide
#   follow birth cohorts, as the excess in drug-related deaths does? Is the excess in these causes
#   now reaching ages 50-74? And what is inside the 'other causes' of the life expectancy gap?
#
# What it does
#   1  Age-period-cohort models of the North:South rate ratio, as in step 3 of script 14, with
#      suicide at ages 15-64 added to drug-related deaths at ages 15-64 and alcohol-related deaths
#      at ages 25-64: by sex, in five-year cells for 1996-2025. Given the deaths in a cell the
#      number in the North is binomial, so a logistic model with log(person-years North /
#      person-years South) as offset models the log rate ratio directly. Age, period and cohort
#      enter as factors. Overdispersion is allowed for: the dispersion is estimated from the full
#      model and tests are F tests. A steady trend cannot be divided between period and cohort. It
#      is given to cohort here, so the period effects have no level and no slope, and the tests of
#      period and of cohort are tests of curvature. Cohort effects are ratios of rate ratios,
#      relative to people born 1956-65. The South includes London. The tables for drug-related and
#      alcohol-related deaths are checked against those written by script 14.
#   2  Four charts. Each is drawn from tables written by scripts 11 and 12 or by step 1; no other
#      estimate is made here.
#      a  death rates at ages 25-49 in the North, the South outside London, and London, by year,
#         for all causes and five cause bands
#      b  the cohort effects of step 1
#      c  the North:South rate ratio at ages 25-49 and at ages 50-74, in three-year moving periods,
#         for drug-related deaths, alcohol-related deaths and suicide
#      d  the life expectancy gap of 2023-25 from each of the 18 cause groups, with the eight groups
#         that the other charts draw together as 'other causes' set out
#   Each death is counted in one cause group: accidental poisoning by drugs or alcohol is with
#   drug-related or alcohol-related deaths, and poisoning that is intentional or of undetermined
#   intent is with suicide.
#
# Inputs
#   output/cause_groups_rates             cell_level_deaths_pop.csv, rates_by_year.csv and
#                                         rate_ratios_and_excess_deaths.csv, written by script 11
#   output/cause_groups_life_expectancy   gap_by_cause.csv and gap_by_age_band_and_cause.csv, written by script 12
#   output/cause_groups_pooled            apc_tests.csv and apc_effects.csv, written by script 14, for the check of step 1
#
# Outputs (written to ./output/cause_groups_further_charts)
#   apc_tests.csv, apc_effects.csv        step 1: model comparisons, and age, period and cohort effects, for the three causes
#   death_rates_by_area_ages_25-49        .svg and .png
#   cohort_effects_drugs_alcohol_suicide  .svg and .png
#   rate_ratios_ages_25-49_and_50-74      .svg and .png
#   life_expectancy_gap_by_cause_group    .svg and .png
#   further_chart_captions.txt            the captions, as text
#   The figures carry no title or caption, so that captions can be set as text beside them.
#
# Needs: dplyr, tidyr, readr, ggplot2 (3.4.0 or later), svglite (installed automatically if absent).
# A few seconds.
# =====================================================================

pkgs <- c("dplyr", "tidyr", "readr", "ggplot2", "svglite")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
stopifnot(packageVersion("ggplot2") >= "3.4.0")
if (!isTRUE(l10n_info()[["UTF-8"]]))                     # the minus signs and dashes in the labels need a UTF-8 locale
  for (loc in c("en_GB.UTF-8", "C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break

# ---- configuration ---------------------------------------------------
dir11    <- file.path("output", "cause_groups_rates")                # written by script 11
dir12    <- file.path("output", "cause_groups_life_expectancy")      # written by script 12
dir14    <- file.path("output", "cause_groups_pooled")               # written by script 14
outdir   <- file.path("output", "cause_groups_further_charts")
fig_font <- "Arial"
ages     <- c("<1", "01-04", sprintf("%02d-%02d", seq(5, 80, 5), seq(9, 84, 5)), "85+")
three    <- c("Drug-related", "Alcohol-related", "Suicide")
apc_spec <- list("Drug-related" = 5:14, "Alcohol-related" = 7:14, "Suicide" = 5:14)      # age groups in the age-period-cohort models: 15-64, 25-64 and 15-64
apc_from <- 1996                                         # six five-year periods, 1996-2000 to 2021-25
ref_born <- 1961                                         # the reference cohort, by its central birth year: born 1956-65
area_cols <- c("North" = "#EB6834", "South excluding London" = "#2A78D6", "London" = "#1BAF7A")
sex_cols  <- c("Women" = "#2A78D6", "Men" = "#EB6834")
ink <- "#0B0B0B"; ink2 <- "#52514E"; hair <- "#E1E0D9"; shade <- "#F0EFEC"; ref_col <- "#C3C2B7"
minus <- intToUtf8(8722); dash <- intToUtf8(8211); lq <- intToUtf8(8216); rq <- intToUtf8(8217)
age_cols  <- setNames(c("#7A4FB5", "#B8860B"), paste0("Ages ", c("25", "50"), dash, c("49", "74")))      # a pair checked for colour-vision deficiency

in_cells <- file.path(dir11, "cell_level_deaths_pop.csv")
for (f in c(in_cells, file.path(dir11, c("rates_by_year.csv", "rate_ratios_and_excess_deaths.csv")),
            file.path(dir12, c("gap_by_cause.csv", "gap_by_age_band_and_cause.csv"))))
  if (!file.exists(f)) stop("Run scripts 11 and 12 first: ", f, " is missing.")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

sig <- function(v, digits = 4) ifelse(is.na(v), NA_character_, formatC(v, format = "g", digits = digits))      # p values as text, so that none is written with spurious decimals
yr_span <- function(a, b) ifelse(a %/% 100 == b %/% 100, sprintf("%d-%02d", a, b %% 100), sprintf("%d-%d", a, b))      # 2001-05, 1996-2000

# ---- 1. age-period-cohort models of the rate ratio, with suicide ----------------------------------
# The cells of script 14: five-year age group by five-year period, North v South (including London), by sex
cells <- read_csv(in_cells, show_col_types = FALSE) %>% filter(cause %in% three, area %in% c("North", "South")) %>%
  mutate(agecat = match(age, ages))
stopifnot(!anyNA(cells$agecat), setequal(cells$cause, three), setequal(cells$sex, c("F", "M")), !anyNA(cells$deaths), !anyNA(cells$pop),
          nrow(cells) == 3 * 2 * 2 * 19 * 45, !any(duplicated(cells[, c("cause", "area", "sex", "age", "year")])))
lex <- cells %>% mutate(sex = ifelse(sex == "M", "men", "women"), period = (year - 1981) %/% 5) %>%
  group_by(cause, sex, area, agecat, period) %>% summarise(deaths = sum(deaths), py = sum(pop), .groups = "drop") %>%
  pivot_wider(names_from = area, values_from = c(deaths, py)) %>%
  mutate(years = yr_span(1981 + 5 * period, 1985 + 5 * period),
         born = (1983 + 5 * period) - (5 * (agecat - 2) + 2),          # central birth year of the ten-year cohort, for five-year age groups
         deaths_both = deaths_North + deaths_South) %>%
  arrange(cause, sex, period, agecat)
stopifnot(nrow(lex) == 3 * 2 * 19 * 9)

born_span <- function(b) yr_span(b - 5, b + 4)
apc_fit <- function(g, s) {
  d <- lex %>% filter(cause == g, sex == s, agecat %in% apc_spec[[g]], 1981 + 5 * period >= apc_from) %>%
    mutate(off = log(py_North / py_South), A = factor(agecat), P = factor(period), C = relevel(factor(born), ref = as.character(ref_born)),
           drift = period - mean(period))
  stopifnot(!anyNA(d$deaths_both), nrow(d) == length(apc_spec[[g]]) * 6)
  fit <- function(terms, family = binomial) glm(reformulate(terms, "cbind(deaths_North, deaths_South)"), family = family, offset = off, data = d)
  m <- list(A = fit("A"), Ad = fit(c("A", "drift")), AP = fit(c("A", "P")), AC = fit(c("A", "C")), APC = fit(c("A", "P", "C")))
  phi <- sum(residuals(m$APC, "pearson")^2) / m$APC$df.residual
  ftest <- function(small, big, what) {
    ddf <- m[[small]]$df.residual - m[[big]]$df.residual; Fv <- ((deviance(m[[small]]) - deviance(m[[big]])) / ddf) / phi
    data.frame(test = what, F = Fv, df1 = ddf, df2 = m$APC$df.residual, p_value = pf(Fv, ddf, m$APC$df.residual, lower.tail = FALSE))
  }
  tests <- bind_rows(ftest("A", "Ad", "steady trend, given age"), ftest("Ad", "AP", "period curvature, given age and trend"),
                     ftest("Ad", "AC", "cohort curvature, given age and trend"), ftest("AP", "APC", "cohort, given age and period"),
                     ftest("AC", "APC", "period, given age and cohort"))
  fits <- data.frame(model = c("age", "age + trend", "age + period", "age + cohort", "age + period + cohort"),
                     deviance = sapply(m, deviance), df = sapply(m, function(z) z$df.residual))
  # the full model again, with the trend given to cohort: period columns that have no level and no slope
  np <- n_distinct(d$period); Pn <- poly(seq_len(np), degree = np - 1)[, -1, drop = FALSE]
  d$Pc <- Pn[d$period - min(d$period) + 1, , drop = FALSE]
  mq <- fit(c("A", "C", "Pc"), family = quasibinomial)
  stopifnot(abs(deviance(mq) - deviance(m$APC)) < 1e-6, abs(summary(mq)$dispersion / phi - 1) < 1e-4)          # the same model, written another way
  b <- coef(mq); V <- vcov(mq); tq <- qt(0.975, mq$df.residual)
  ic <- grep("^C", names(b)); ip <- grep("^Pc", names(b)); ia <- grep("^A", names(b))
  coh <- data.frame(born = c(ref_born, as.numeric(sub("^C", "", names(b)[ic]))), est = c(0, b[ic]), se = c(0, sqrt(diag(V)[ic])))
  seen <- d %>% group_by(born) %>% summarise(deaths_North = sum(deaths_North), deaths_South = sum(deaths_South),
                                             ages_seen = paste(ages[min(agecat)], "to", ages[max(agecat)]), .groups = "drop")
  coh <- left_join(coh, seen, by = "born") %>% arrange(born) %>%
    transmute(effect = "cohort", level = paste("born", born_span(born)), born, ratio = exp(est), lo = exp(est - tq * se), hi = exp(est + tq * se),
              deaths_North, deaths_South, ages_seen)
  pe <- as.vector(Pn %*% b[ip]); pse <- sqrt(diag(Pn %*% V[ip, ip] %*% t(Pn)))
  per <- data.frame(effect = "period, curvature only", level = sort(unique(d$years)), born = NA, ratio = exp(pe), lo = exp(pe - tq * pse), hi = exp(pe + tq * pse))
  # rate ratio by age for the reference cohort, period effects at their average
  La <- cbind(1, rbind(0, diag(length(ia)))); ea <- as.vector(La %*% b[c(1, ia)]); sa <- sqrt(diag(La %*% V[c(1, ia), c(1, ia)] %*% t(La)))
  age <- data.frame(effect = "age, for the reference cohort (North:South rate ratio)", level = ages[sort(unique(d$agecat))], born = NA,
                    ratio = exp(ea), lo = exp(ea - tq * sa), hi = exp(ea + tq * sa))
  list(tests = cbind(cause = g, sex = s, dispersion = phi, tests), fits = cbind(cause = g, sex = s, dispersion = phi, fits),
       effects = cbind(cause = g, sex = s, bind_rows(age, per, coh)))
}
apc <- unlist(lapply(names(apc_spec), function(g) lapply(c("women", "men"), function(s) apc_fit(g, s))), recursive = FALSE)
apc_tests   <- bind_rows(lapply(apc, `[[`, "tests")); apc_fits <- bind_rows(lapply(apc, `[[`, "fits")); apc_effects <- bind_rows(lapply(apc, `[[`, "effects"))
write_csv(bind_rows(apc_fits %>% transmute(cause, sex, dispersion = round(dispersion, 3), item = paste("fit:", model), deviance = round(deviance, 2), df),
                    apc_tests %>% transmute(cause, sex, dispersion = round(dispersion, 3), item = paste("test:", test), F = round(F, 3), df1, df2, p_value = sig(p_value, 3))),
          file.path(outdir, "apc_tests.csv"), na = "")
write_csv(apc_effects %>% transmute(cause, sex, effect, level, ratio = sprintf("%.4f", ratio), lo = sprintf("%.4f", lo), hi = sprintf("%.4f", hi), deaths_North, deaths_South, ages_seen),
          file.path(outdir, "apc_effects.csv"), na = "")
# The models for drug-related and alcohol-related deaths are those of script 14, so the two scripts
# must write the same figures for them. The check is made on the files, as text.
as_text <- function(f) as.data.frame(read_csv(f, col_types = cols(.default = col_character())))
checked_14 <- all(file.exists(file.path(dir14, c("apc_tests.csv", "apc_effects.csv"))))
if (checked_14) for (f in c("apc_tests.csv", "apc_effects.csv")) {
  mine <- as_text(file.path(outdir, f)); mine <- mine[mine$cause != "Suicide", ]; rownames(mine) <- NULL
  stopifnot(identical(mine, as_text(file.path(dir14, f))))
}

# ---- 2. figures -----------------------------------------------------------------------------------
# All text in Arial. Where Arial is not installed (Linux), the metric-compatible Liberation Sans
# is registered under that name for drawing, and the SVG still names Arial.
if (.Platform$OS.type == "windows") grDevices::windowsFonts(Arial = grDevices::windowsFont("Arial"))
if (requireNamespace("systemfonts", quietly = TRUE) && !any(systemfonts::system_fonts()$family == fig_font)) {
  lib  <- systemfonts::system_fonts() %>% filter(family == "Liberation Sans")
  pick <- function(sty) { f <- lib$path[lib$style == sty]; if (length(f)) f[1] else lib$path[1] }
  if (nrow(lib)) systemfonts::register_font(fig_font, plain = pick("Regular"), bold = pick("Bold"),
                                            italic = pick("Italic"), bolditalic = pick("Bold Italic"))
}
# svglite styles its shapes through a style sheet inside the file. Word and some other programs
# draw SVG without reading style sheets, so every style is written here as plain attributes on
# the element it applies to, and the style sheet is removed (as in scripts 4 and 5).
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
  for (d in names(defaults)) {
    add <- shape & !grepl(paste0("(^| )", d, "='"), a)
    a[add] <- paste0(a[add], " ", d, "='", defaults[[d]], "'")
  }
  bare <- sub("\\s*style='[^']*'", "", e[i], perl = TRUE)
  end  <- regmatches(bare, regexpr("\\s*/?>$", bare, perl = TRUE))
  e[i] <- paste0(substr(bare, 1, nchar(bare) - nchar(end)), " ", a, end)
  regmatches(lines, m) <- relist(e, el)
  s <- paste(lines, collapse = "\n")
  s <- sub("(?s)<defs>\\s*<style\\b.*?</style>\\s*</defs>\\n?", "", s, perl = TRUE)
  ids <- unique(regmatches(s, gregexpr("(?<=<clipPath id=')[^']+", s, perl = TRUE))[[1]])     # plain names for the clipping paths
  for (k in seq_along(ids)) {
    s <- gsub(paste0("id='", ids[k], "'"), paste0("id='clip", k, "'"), s, fixed = TRUE)
    s <- gsub(paste0("url(#", ids[k], ")"), paste0("url(#clip", k, ")"), s, fixed = TRUE)
  }
  stopifnot(!grepl("\\sstyle=", s, perl = TRUE), !grepl("<style", s, fixed = TRUE))
  writeLines(s, file, useBytes = TRUE)
}
save_fig <- function(p, name, w, h) {
  svg_file <- file.path(outdir, paste0(name, ".svg"))
  ggsave(svg_file, p, device = svglite::svglite, width = w, height = h)
  plain_svg(svg_file)
  ggsave(file.path(outdir, paste0(name, ".png")), p, width = w, height = h, dpi = 200, bg = "white")
}
base_theme <- theme_minimal(base_size = 9, base_family = fig_font) +
  theme(text = element_text(colour = ink), axis.text = element_text(colour = ink2), panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = hair, linewidth = 0.25), strip.text = element_text(face = "bold", hjust = 0, colour = ink),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), plot.margin = margin(6, 10, 6, 6))
span_label <- function(v) sub("-", dash, v, fixed = TRUE)

# 2a. death rates by area, ages 25-49
causes1 <- c("All causes", "Cardiovascular", "Cancer", "Alcohol-related", "Drug-related", "Suicide")
ry <- read_csv(file.path(dir11, "rates_by_year.csv"), show_col_types = FALSE) %>%
  filter(sex == "persons", ages == "25-49", area %in% c("North", "SouthXL", "London"), cause %in% causes1) %>%
  mutate(area = factor(ifelse(area == "SouthXL", "South excluding London", area), names(area_cols)), panel = factor(cause, causes1))
stopifnot(nrow(ry) == 6 * 3 * 45, !anyNA(ry$rate), !anyNA(ry$area), all(ry$rate_lo <= ry$rate & ry$rate <= ry$rate_hi))
p1 <- ggplot(ry, aes(year, rate, colour = area, fill = area, shape = area)) +
  annotate("rect", xmin = 2019.5, xmax = 2022.5, ymin = -Inf, ymax = Inf, fill = shade) +
  geom_ribbon(aes(ymin = rate_lo, ymax = rate_hi), alpha = 0.18, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 0.6) +
  geom_point(data = function(d) d[d$year %% 5 == 0, ], size = 1.5, fill = "white", stroke = 0.6) +
  facet_wrap(~ panel, ncol = 3, scales = "free_y") +
  scale_colour_manual(values = area_cols) + scale_fill_manual(values = area_cols, guide = "none") + scale_shape_manual(values = c(16, 21, 24)) +
  scale_x_continuous(breaks = seq(1985, 2025, 10)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.06))) +
  labs(x = NULL, y = "Deaths per 100,000 a year") + base_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(0.5, "cm"))
save_fig(p1, "death_rates_by_area_ages_25-49", 7.5, 4.8)

# 2b. the cohort effects, read from the table written in step 1
born_label <- function(b) ifelse(b - 5 < 2000 & b + 4 >= 2000, paste0(b - 5, dash, b + 4), paste0(b - 5, dash, substr(b + 4, 3, 4)))
ce <- read_csv(file.path(outdir, "apc_effects.csv"), show_col_types = FALSE) %>% filter(effect == "cohort") %>%
  mutate(born = as.numeric(substr(level, 6, 9)) + 5, panel = factor(cause, three),
         sex = factor(ifelse(sex == "women", "Women", "Men"), names(sex_cols)), xx = born + ifelse(sex == "Women", -0.6, 0.6))
y2 <- c(0.2, 4.6)
stopifnot(nrow(ce) == 2 * (15 + 13 + 15), !anyNA(ce$panel), !anyNA(ce$born), min(ce$lo) >= y2[1], max(ce$hi) <= y2[2],
          all(ce$ratio[ce$born == 1961] == 1))
p2 <- ggplot(ce, aes(xx, ratio, colour = sex, shape = sex)) +
  geom_hline(yintercept = 1, colour = ref_col, linewidth = 0.4) +
  geom_linerange(aes(ymin = lo, ymax = hi), linewidth = 0.4, show.legend = FALSE) +
  geom_line(linewidth = 0.6) + geom_point(size = 1.7, fill = "white", stroke = 0.7) +
  facet_wrap(~ panel, ncol = 3) +
  scale_colour_manual(values = sex_cols) + scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(breaks = seq(1936, 2006, 10), labels = born_label) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2, 4), labels = function(v) formatC(v, format = "g")) +
  coord_cartesian(ylim = y2) +
  labs(x = "Born", y = paste0("North:South rate ratio,\nrelative to people born 1956", dash, "65")) + base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid.major.x = element_blank(), panel.spacing = unit(0.5, "cm"))
save_fig(p2, "cohort_effects_drugs_alcohol_suicide", 7.5, 3.7)

# 2c. rate ratios at ages 25-49 and 50-74, three-year moving periods
rr <- read_csv(file.path(dir11, "rate_ratios_and_excess_deaths.csv"), show_col_types = FALSE) %>%
  filter(comparison == "N_vs_S", n_years == 3, sex == "persons", ages %in% c("25-49", "50-74"), cause %in% three) %>%
  mutate(mid = as.numeric(substr(period, 1, 4)) + 1, panel = factor(cause, three),
         band = factor(paste0("Ages ", sub("-", dash, ages, fixed = TRUE)), names(age_cols)))
stopifnot(nrow(rr) == 3 * 2 * 43, !anyNA(rr$rate_ratio), !anyNA(rr$rr_lo), !anyNA(rr$band), setequal(rr$mid, 1982:2024))
y3 <- c(floor(20 * min(rr$rr_lo)) / 20, ceiling(10 * max(rr$rr_hi)) / 10)
p3 <- ggplot(rr, aes(mid, rate_ratio, colour = band, fill = band, shape = band)) +
  annotate("rect", xmin = 2019.5, xmax = 2022.5, ymin = y3[1] / 10, ymax = Inf, fill = shade) +      # a log scale has no zero
  geom_hline(yintercept = 1, colour = ref_col, linewidth = 0.4) +
  geom_ribbon(aes(ymin = rr_lo, ymax = rr_hi), alpha = 0.18, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 0.6) +
  geom_point(data = function(d) d[d$mid %% 5 == 0, ], size = 1.5, fill = "white", stroke = 0.6) +
  facet_wrap(~ panel, ncol = 3) +
  scale_colour_manual(values = age_cols) + scale_fill_manual(values = age_cols, guide = "none") + scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(breaks = seq(1985, 2025, 10)) +
  scale_y_log10(breaks = c(0.5, 0.75, 1, 1.5, 2), labels = function(v) formatC(v, format = "g")) +
  coord_cartesian(ylim = y3) +
  labs(x = "Middle year of the three-year period", y = "North:South rate ratio") + base_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(0.5, "cm"))
save_fig(p3, "rate_ratios_ages_25-49_and_50-74", 7.5, 3.5)

# 2d. the life expectancy gap from each cause group, 2023-25
other8 <- c("All other causes", "Digestive", "Symptoms, signs and ill-defined causes", "Genitourinary", "Other mental, behavioural and neurological",
            "Diabetes", "COVID-19", "Other external causes")
g_names <- c("Causes shown by name in the charts", paste0("Causes drawn together as ", lq, "other causes", rq))
lg <- read_csv(file.path(dir12, "gap_by_cause.csv"), show_col_types = FALSE) %>%
  filter(period == "2023-25", kind == "group")
stopifnot(nrow(lg) == 2 * 18, all(other8 %in% lg$cause), setequal(lg$sex, c("men", "women")))
ord <- lg %>% group_by(cause) %>% summarise(m = mean(years), .groups = "drop") %>% mutate(other = cause %in% other8) %>%
  arrange(other, desc(m)) %>% mutate(pos = rev(seq_len(n())))                    # named causes above, each set in order of size
lg <- lg %>% left_join(ord, by = "cause") %>%
  mutate(grp = factor(ifelse(other, g_names[2], g_names[1]), g_names), sex = factor(ifelse(sex == "women", "Women", "Men"), names(sex_cols)),
         y = pos + ifelse(sex == "Women", 0.17, -0.17))
lab4 <- setNames(ord$cause, ord$pos); lab4[lab4 == "All other causes"] <- "All other causes (the residual group)"
u25 <- read_csv(file.path(dir12, "gap_by_age_band_and_cause.csv"), show_col_types = FALSE) %>%
  filter(period == "2023-25", ages == "Under 25")
stopifnot(nrow(u25) == 2)
note4 <- data.frame(grp = factor(g_names[2], g_names), x = max(lg$years_hi[lg$cause == "All other causes"]) + 0.02, y = ord$pos[ord$cause == "All other causes"],
                    label = sprintf("of which under age 25: %.2f in men, %.2f in women", u25$`All other causes`[u25$sex == "men"], u25$`All other causes`[u25$sex == "women"]))
p4 <- ggplot(lg, aes(years, y, colour = sex, shape = sex)) +
  geom_vline(xintercept = 0, colour = ref_col, linewidth = 0.4) +
  geom_linerange(aes(xmin = years_lo, xmax = years_hi), linewidth = 0.45, show.legend = FALSE) +
  geom_point(size = 1.8, fill = "white", stroke = 0.7) +
  geom_text(data = note4, aes(x, y, label = label), inherit.aes = FALSE, hjust = 0, size = 7.2 / .pt, family = fig_font, colour = ink2) +
  facet_wrap(~ grp, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = sex_cols) + scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(breaks = seq(0, 0.5, 0.1), labels = function(v) formatC(v, format = "f", digits = 1), expand = expansion(mult = c(0.02, 0.04))) +
  scale_y_continuous(breaks = ord$pos, labels = lab4[as.character(ord$pos)], expand = expansion(add = 0.6)) +
  labs(x = paste0("Years of the gap in life expectancy at birth, 2023", dash, "25"), y = NULL) + base_theme +
  theme(panel.grid.major.y = element_blank(), panel.spacing = unit(0.4, "cm"), axis.text.y = element_text(colour = ink))
save_fig(p4, "life_expectancy_gap_by_cause_group", 7.5, 5.4)

# ---- captions, as text ----------------------------------------------------------------------------
src <- "Sources: ONS death registrations, extract of December 2026, in which each death is counted in one cause group; ONS mid-year population estimates."
captions <- c(
  paste0("Death rates at ages 25", dash, "49 in the North, the South outside London, and London, by cause, 1981", dash, "2025"),
  paste("Persons, by single year. Rates are directly age-standardised to the 2013 European Standard Population within the age band. Bands are 95% confidence intervals; the grey strip marks",
        paste0("2020", dash, "22."), "Each panel has its own scale. Cancer is breast cancer and other cancers together.", src),
  "",
  "Northern excess in death rates from drug-related causes, alcohol-related causes and suicide, by birth cohort",
  paste("Ratio of the North:South rate ratio to that of people born", paste0("1956", dash, "65,"),
        "from age-period-cohort models of the rate ratio in five-year cells,", paste0("1996", dash, "2025"), "(drug-related deaths and suicide at ages", paste0("15", dash, "64,"),
        "alcohol-related causes at ages", paste0("25", dash, "64)."), "A steady trend cannot be divided between period and cohort and is given to cohort here.",
        "Lines are 95% confidence intervals, which allow for overdispersion. The South includes London.", src),
  "",
  paste0("North:South rate ratio at ages 25", dash, "49 and 50", dash, "74 for drug-related causes, alcohol-related causes and suicide, by three-year period, 1981", dash, "2025"),
  paste("Persons. Rate ratios from Poisson models of deaths on area, five-year age group and sex, for three-year moving periods drawn at their middle year. Bands are 95% confidence intervals; the grey strip marks",
        paste0("2020", dash, "22."), "The South includes London.", src),
  "",
  paste0("The North", dash, "South gap in life expectancy at birth from each cause group, by sex, 2023", dash, "25"),
  paste("Years of the gap (South minus North) from each of the 18 cause groups, from", paste0("Arriaga", rq, "s"),
        "division of the gap by age, shared among causes within each age group, with 95% intervals from 2,000 simulated sets of deaths.",
        "The lower panel sets out the eight groups that the other charts draw together as", paste0(lq, "other causes", rq, "."),
        "The residual group is every cause outside the other 17 groups: in ICD-10 terms infections other than HIV and COVID-19, non-malignant neoplasms, diseases of the blood,",
        "endocrine and metabolic disease other than diabetes, diseases of the skin and of the musculoskeletal system, maternal deaths, conditions arising in the perinatal period and congenital anomalies.",
        "The South includes London. The numbers are in gap_by_cause.csv, written by script 12.", src))
writeLines(enc2utf8(captions), file.path(outdir, "further_chart_captions.txt"), useBytes = TRUE)

# ---- summary ----------------------------------------------------------------------------------------
cat("\nAge-period-cohort models of the North:South rate ratio, 1996-2025: tests (F on df1 and df2, p)\n")
print(as.data.frame(apc_tests %>% filter(test %in% c("cohort, given age and period", "period, given age and cohort")) %>%
                      transmute(cause, sex, dispersion = round(dispersion, 2), test, F = round(F, 2), df1, df2, p = sig(p_value, 3))), row.names = FALSE)
cat("\nCohort effects: ratio of the North:South rate ratio to that of people born 1956-65 (95% interval)\n")
print(as.data.frame(apc_effects %>% filter(effect == "cohort", born %in% c(1971, 1976, 1981, 1996)) %>%
                      transmute(cause, sex, born = level, ratio = sprintf("%.2f (%.2f to %.2f)", ratio, lo, hi))), row.names = FALSE)
cat(if (checked_14) "\nThe tables for drug-related and alcohol-related deaths equal those of script 14.\n"
    else "\nScript 14 has not been run, so step 1 was not compared with it.\n")
cat("Files written to", normalizePath(outdir), "\n"); print(list.files(outdir))
