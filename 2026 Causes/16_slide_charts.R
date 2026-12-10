# =====================================================================
# North-South divide in English mortality by cause of death, 1981-2025
# Script 16 of 16: nine of the main charts drawn again for slides, each at the size it takes on a
#                 16:9 slide, with no text smaller than 18 points and fewer panels
#
# Iain Buchan, 9 Dec 2026; charts g to i added 10 Dec 2026. Exploratory work in progress; not peer reviewed.
#
# Why
#   The charts of scripts 10 to 15 are sized for a journal page, and their text is too small to
#   read when they are shown on a slide. This script draws nine of them again at the size they are
#   shown on a 16:9 slide (13.33 x 7.5 inches).
#
# What it does
#   Draws nine charts from tables written by scripts 10, 11, 12 and 15; no estimate is made here.
#   a  the northern excess in death rates at ages 25-49, all causes, in three-year moving periods
#   b  death rates at ages 25-49 in the North, the South outside London, and London, all causes, by year
#   c  the share of the North-South gap in death rates at ages 25-49 from each cause, 1981-90 and 2023-25
#   d  the cohort effects of script 15: drug-related deaths, alcohol-related deaths and suicide
#   e  the North:South rate ratio at ages 25-49 for cardiovascular disease, in three-year moving periods
#   f  the North:South rate ratio at ages 25-49 and 50-74 for drug-related deaths, alcohol-related
#      deaths and suicide, in three-year moving periods
#   g  the northern excess at ages 25-49 divided among nine cause groups, in three-year moving
#      periods, women and men (chart 8a of script 10)
#   h  the share of the North-South gap from ten cause groups at ages 0-24, 25-49, 50-74 and 75 and
#      over, 2023-25, women and men (chart 8c of script 10, with ten groups in place of 18)
#   i  the gap in life expectancy at birth from the same ten cause groups, 2023-25, women and men
#      (chart 2d of script 15, with ten groups in place of 18)
#   Persons in charts a to c, e and f; women and men in charts d and g to i. The South includes
#   London, except in chart b. The northern excess is 100 x (rate ratio - 1), with the rate ratio
#   from the Poisson model of script 11; in chart g, as in script 10, it is the gap in directly
#   standardised death rates as a percentage of the South's rate, and each band is the gap from one
#   cause as a percentage of the South's all-cause rate. Shares of the gap are those of script 10:
#   the gap in directly standardised death rates from each cause as a percentage of the gap from
#   all causes. The groups of charts c, g, h and i count each death once, so the shares add up to
#   100, the bands of chart g add up to the line, and the years of chart i add up to the gap.
#
# Inputs
#   output/cause_groups                   excess_by_cause_group_periods.csv and excess_by_cause_group_moving.csv, written by script 10
#   output/cause_groups_rates             rates_by_year.csv and rate_ratios_and_excess_deaths.csv, written by script 11
#   output/cause_groups_life_expectancy   gap_by_cause.csv and life_expectancy_by_period.csv, written by script 12
#   output/cause_groups_further_charts    apc_effects.csv, written by script 15
#
# Outputs (written to ./output/slide_charts), each chart as .svg and .png
#   slide_northern_excess_ages_25-49              7.55 x 5.35 inches
#   slide_death_rates_by_area_ages_25-49          7.55 x 5.35
#   slide_share_of_gap_by_cause_ages_25-49        7.55 x 5.35
#   slide_cohort_effects                          12.33 x 3.95
#   slide_cardiovascular_rate_ratio_ages_25-49    7.55 x 5.35
#   slide_rate_ratios_ages_25-49_and_50-74        12.33 x 3.95
#   slide_northern_excess_by_cause_ages_25-49     12.33 x 5.35
#   slide_share_of_gap_by_cause_and_age_2023-25   12.33 x 5.35
#   slide_life_expectancy_gap_by_cause_2023-25    7.55 x 5.35
#   slide_chart_notes.txt                         what each chart shows, as text to set beside it
#   The charts carry no title, caption or estimate, so that these can be set as text on the slide.
#
# Needs: dplyr, readr, ggplot2 (3.4.0 or later), svglite (installed automatically if absent).
# A few seconds.
# =====================================================================

pkgs <- c("dplyr", "readr", "ggplot2", "svglite")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
stopifnot(packageVersion("ggplot2") >= "3.4.0")
if (!isTRUE(l10n_info()[["UTF-8"]]))                     # the minus signs and dashes in the labels need a UTF-8 locale
  for (loc in c("en_GB.UTF-8", "C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break

# ---- configuration ---------------------------------------------------
dir10    <- file.path("output", "cause_groups")                      # written by script 10
dir11    <- file.path("output", "cause_groups_rates")                # written by script 11
dir12    <- file.path("output", "cause_groups_life_expectancy")      # written by script 12
dir15    <- file.path("output", "cause_groups_further_charts")       # written by script 15
outdir   <- file.path("output", "slide_charts")
fig_font <- "Arial"
pt       <- 18                                           # the smallest text on any chart, in points, at the size it is shown
narrow   <- c(7.55, 5.35)                                # a chart beside a column of text on a 13.33 x 7.5 inch slide
wide     <- c(12.33, 3.95)                               # a chart across the slide, with two short paragraphs below it
full     <- c(12.33, 5.35)                               # a chart across the slide, with one line of notes below it
three    <- c("Drug-related", "Alcohol-related", "Suicide")
area_cols <- c("North" = "#EB6834", "South outside London" = "#2A78D6", "London" = "#1BAF7A")       # colours as in script 15
sex_cols  <- c("Women" = "#2A78D6", "Men" = "#EB6834")
ink <- "#0B0B0B"; ink2 <- "#52514E"; hair <- "#E1E0D9"; shade <- "#F0EFEC"; ref_col <- "#C3C2B7"
excess_col <- "#EB6834"; cvd_col <- "#6250D6"                                                      # the North, and cardiovascular disease as in script 10
minus <- intToUtf8(8722); dash <- intToUtf8(8211); apos <- intToUtf8(8217)
dementia <- paste0("Dementia and Alzheimer", apos, "s disease")                                       # as named in the tables of scripts 10 and 12
age_cols  <- setNames(c("#7A4FB5", "#B8860B"), paste0("Ages ", c("25", "50"), dash, c("49", "74")))  # as in script 15
period_cols <- setNames(c("#1F2F46", "#B9C3CF"), paste0(c("2023", "1981"), dash, c("25", "90")))      # dark for now, light for then

inputs <- c(file.path(dir10, c("excess_by_cause_group_periods.csv", "excess_by_cause_group_moving.csv")),
            file.path(dir11, c("rates_by_year.csv", "rate_ratios_and_excess_deaths.csv")),
            file.path(dir12, c("gap_by_cause.csv", "life_expectancy_by_period.csv")), file.path(dir15, "apc_effects.csv"))
for (f in inputs) if (!file.exists(f)) stop("Run scripts 10, 11, 12 and 15 first: ", f, " is missing.")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

# ---- fonts and files, as in script 15 ----------------------------------------------------------------
# All text in Arial. Where Arial is not installed (Linux), the metric-compatible Liberation Sans
# is registered under that name for drawing, and the SVG still names Arial.
if (.Platform$OS.type == "windows") grDevices::windowsFonts(Arial = grDevices::windowsFont("Arial"))
if (requireNamespace("systemfonts", quietly = TRUE) && !any(systemfonts::system_fonts()$family == fig_font)) {
  lib  <- systemfonts::system_fonts() %>% filter(family == "Liberation Sans")
  pick <- function(sty) { f <- lib$path[lib$style == sty]; if (length(f)) f[1] else lib$path[1] }
  if (nrow(lib)) systemfonts::register_font(fig_font, plain = pick("Regular"), bold = pick("Bold"),
                                            italic = pick("Italic"), bolditalic = pick("Bold Italic"))
}
# svglite styles its shapes through a style sheet inside the file. PowerPoint, Word and some other
# programs draw SVG without reading style sheets, so every style is written here as plain attributes
# on the element it applies to, and the style sheet is removed (as in scripts 4, 5 and 15).
plain_svg <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  defaults <- c(fill = "none", stroke = "#000000", "stroke-linecap" = "round", "stroke-linejoin" = "round")
  m  <- gregexpr("<(line|polyline|polygon|path|rect|circle|text)\\b[^>]*>", lines, perl = TRUE)
  el <- regmatches(lines, m)
  e  <- unlist(el)
  i  <- grepl("\\sstyle='[^']*'", e, perl = TRUE)
  a  <- gsub("\"", "", sub("^.*?\\sstyle='([^']*)'.*$", "\\1", e[i], perl = TRUE), fixed = TRUE)
  a  <- trimws(gsub("\\s*([^:;]+?)\\s*:\\s*([^;]*?)\\s*(;|$)", "\\1='\\2' ", a, perl = TRUE))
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
  ids <- unique(regmatches(s, gregexpr("(?<=<clipPath id=')[^']+", s, perl = TRUE))[[1]])
  for (k in seq_along(ids)) {
    s <- gsub(paste0("id='", ids[k], "'"), paste0("id='clip", k, "'"), s, fixed = TRUE)
    s <- gsub(paste0("url(#", ids[k], ")"), paste0("url(#clip", k, ")"), s, fixed = TRUE)
  }
  stopifnot(!grepl("\\sstyle=", s, perl = TRUE), !grepl("<style", s, fixed = TRUE))
  writeLines(s, file, useBytes = TRUE)
}
save_fig <- function(p, name, size) {
  svg_file <- file.path(outdir, paste0(name, ".svg"))
  ggsave(svg_file, p, device = svglite::svglite, width = size[1], height = size[2])
  plain_svg(svg_file)
  ggsave(file.path(outdir, paste0(name, ".png")), p, width = size[1], height = size[2], dpi = 300, bg = "white")
}
slide_theme <- theme_minimal(base_size = pt, base_family = fig_font) +
  theme(text = element_text(colour = ink, size = pt), axis.text = element_text(colour = ink2, size = pt), axis.title = element_text(size = pt),
        legend.text = element_text(size = pt), strip.text = element_text(face = "bold", hjust = 0, colour = ink, size = pt + 2),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = hair, linewidth = 0.4),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.key.width = unit(1.6, "cm"),
        legend.margin = margin(0, 0, 0, 0), plot.margin = margin(8, 16, 8, 8))
span_label <- function(v) sub("-", dash, v, fixed = TRUE)
num_label  <- function(v) sub("-", minus, formatC(v, format = "g"), fixed = TRUE)
strip_2020 <- function(lo) annotate("rect", xmin = 2019.5, xmax = 2022.5, ymin = lo, ymax = Inf, fill = shade)      # the pandemic years

rr_all <- read_csv(file.path(dir11, "rate_ratios_and_excess_deaths.csv"), show_col_types = FALSE)
moving <- function(cmp, ag, cs) {                         # three-year moving periods, persons, drawn at their middle year
  d <- rr_all %>% filter(comparison == cmp, n_years == 3, sex == "persons", ages %in% ag, cause %in% cs) %>%
    mutate(mid = as.numeric(substr(period, 1, 4)) + 1)
  stopifnot(nrow(d) == 43 * length(ag) * length(cs), setequal(d$mid, 1982:2024), !anyNA(d$rate_ratio), !anyNA(d$rr_lo), !anyNA(d$rr_hi),
            all(d$rr_lo <= d$rate_ratio & d$rate_ratio <= d$rr_hi))
  d
}

# ---- a. the northern excess at ages 25-49, all causes ----------------------------------------------------
xa <- moving("N_vs_S", "25-49", "All causes") %>% mutate(x = 100 * (rate_ratio - 1), lo = 100 * (rr_lo - 1), hi = 100 * (rr_hi - 1))
pa <- ggplot(xa, aes(mid, x)) +
  strip_2020(-Inf) +
  geom_hline(yintercept = 0, colour = ref_col, linewidth = 0.6) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = excess_col, alpha = 0.22) +
  geom_line(colour = excess_col, linewidth = 1.3) +
  scale_x_continuous(breaks = seq(1985, 2025, 10)) +
  scale_y_continuous(breaks = seq(0, 60, 10), expand = expansion(mult = c(0, 0.04))) + expand_limits(y = 0) +
  labs(x = NULL, y = "Northern excess in the death rate (%)") + slide_theme +
  theme(panel.grid.major.x = element_blank())
save_fig(pa, "slide_northern_excess_ages_25-49", narrow)

# ---- b. death rates by area at ages 25-49, all causes ------------------------------------------------------
ry <- read_csv(file.path(dir11, "rates_by_year.csv"), show_col_types = FALSE) %>%
  filter(sex == "persons", ages == "25-49", area %in% c("North", "SouthXL", "London"), cause == "All causes") %>%
  mutate(area = factor(ifelse(area == "SouthXL", "South outside London", area), names(area_cols)))
stopifnot(nrow(ry) == 3 * 45, !anyNA(ry$rate), !anyNA(ry$area), all(ry$rate_lo <= ry$rate & ry$rate <= ry$rate_hi))
pb <- ggplot(ry, aes(year, rate, colour = area, fill = area, shape = area)) +
  strip_2020(-Inf) +
  geom_ribbon(aes(ymin = rate_lo, ymax = rate_hi), alpha = 0.2, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 1.2) +
  geom_point(data = function(d) d[d$year %% 5 == 0, ], size = 3.4, fill = "white", stroke = 1.2) +
  scale_colour_manual(values = area_cols) + scale_fill_manual(values = area_cols, guide = "none") + scale_shape_manual(values = c(16, 21, 24)) +
  scale_x_continuous(breaks = seq(1985, 2025, 10)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Deaths per 100,000 a year") + slide_theme +
  theme(panel.grid.major.x = element_blank()) + guides(colour = guide_legend(nrow = 1))
save_fig(pb, "slide_death_rates_by_area_ages_25-49", narrow)

# ---- c. share of the gap from each cause, 1981-90 and 2023-25 -------------------------------------------------
groups_c <- c("Drug-related" = "Drug-related", "Alcohol-related" = "Alcohol-related", "Suicide" = "Suicide", "Cardiovascular" = "Cardiovascular",
              "Cancer" = "Cancer", "Respiratory" = "Respiratory", "Accidents" = "Accidents", "Other causes with dementia" = "Other causes", "HIV" = "HIV")
sc <- read_csv(file.path(dir10, "excess_by_cause_group_periods.csv"), show_col_types = FALSE) %>%
  filter(sex == "persons", ages == "25-49", period %in% c("1981-90", "2023-25"), cause %in% names(groups_c))
stopifnot(nrow(sc) == 2 * length(groups_c), !anyNA(sc$share_of_gap_pct), !anyNA(sc$share_lo), !anyNA(sc$share_hi),
          all(abs(tapply(sc$share_of_gap_pct, sc$period, sum) - 100) < 0.5))      # the nine groups count each death once
sc <- sc %>% mutate(group = factor(groups_c[cause], rev(unname(groups_c))), period = factor(span_label(period), names(period_cols)))
pc <- ggplot(sc, aes(share_of_gap_pct, group, fill = period)) +
  geom_vline(xintercept = 0, colour = ref_col, linewidth = 0.6) +
  geom_col(position = position_dodge(width = 0.82), width = 0.78) +
  geom_errorbar(aes(xmin = share_lo, xmax = share_hi), orientation = "y", position = position_dodge(width = 0.82), width = 0.35,
                colour = ink, linewidth = 0.6) +
  scale_fill_manual(values = period_cols, breaks = rev(names(period_cols))) +
  scale_x_continuous(breaks = seq(-20, 80, 20), labels = num_label, expand = expansion(mult = c(0.02, 0.03))) +
  labs(x = paste0("Share of the North", dash, "South gap (%)"), y = NULL) + slide_theme +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink))
save_fig(pc, "slide_share_of_gap_by_cause_ages_25-49", narrow)

# ---- d. cohort effects, read from the table written by script 15 ---------------------------------------------
ce <- read_csv(file.path(dir15, "apc_effects.csv"), show_col_types = FALSE) %>% filter(effect == "cohort") %>%
  mutate(born = as.numeric(substr(level, 6, 9)) + 5, panel = factor(cause, three),
         sex = factor(ifelse(sex == "women", "Women", "Men"), names(sex_cols)),
         xx = born - 0.5 + ifelse(sex == "Women", -0.7, 0.7))          # drawn at the middle of the ten years of birth
yd <- c(0.2, 4.6)
stopifnot(nrow(ce) == 2 * (15 + 13 + 15), !anyNA(ce$panel), !anyNA(ce$born), min(ce$lo) >= yd[1], max(ce$hi) <= yd[2],
          all(ce$ratio[ce$born == 1961] == 1))
pd <- ggplot(ce, aes(xx, ratio, colour = sex, shape = sex)) +
  geom_hline(yintercept = 1, colour = ref_col, linewidth = 0.6) +
  geom_linerange(aes(ymin = lo, ymax = hi), linewidth = 0.7, show.legend = FALSE) +
  geom_line(linewidth = 1.1) + geom_point(size = 3.2, fill = "white", stroke = 1.1) +
  facet_wrap(~ panel, ncol = 3) +
  scale_colour_manual(values = sex_cols) + scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(breaks = seq(1940, 2000, 20)) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2, 4), labels = num_label) +
  coord_cartesian(ylim = yd) +
  labs(x = "Year of birth (middle of the ten-year cohort)", y = paste0("Ratio to people born 1956", dash, "65")) + slide_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(1.4, "cm"))
save_fig(pd, "slide_cohort_effects", wide)

# ---- e. the North:South rate ratio for cardiovascular disease at ages 25-49 -----------------------------------
xe <- moving("N_vs_S", "25-49", "Cardiovascular")
pe <- ggplot(xe, aes(mid, rate_ratio)) +
  strip_2020(-Inf) +
  geom_hline(yintercept = 1, colour = ref_col, linewidth = 0.6) +
  geom_ribbon(aes(ymin = rr_lo, ymax = rr_hi), fill = cvd_col, alpha = 0.2) +
  geom_line(colour = cvd_col, linewidth = 1.3) +
  scale_x_continuous(breaks = seq(1985, 2025, 10)) +
  scale_y_continuous(breaks = seq(1, 2, 0.1), labels = function(v) formatC(v, format = "f", digits = 1)) +
  expand_limits(y = 1) +
  labs(x = NULL, y = "North:South rate ratio") + slide_theme +
  theme(panel.grid.major.x = element_blank())
save_fig(pe, "slide_cardiovascular_rate_ratio_ages_25-49", narrow)

# ---- f. rate ratios at ages 25-49 and 50-74 for the three causes -------------------------------------------------
xf <- moving("N_vs_S", c("25-49", "50-74"), three) %>%
  mutate(panel = factor(cause, three), band = factor(paste0("Ages ", sub("-", dash, ages, fixed = TRUE)), names(age_cols)))
yf <- c(floor(20 * min(xf$rr_lo)) / 20, ceiling(10 * max(xf$rr_hi)) / 10)
pf <- ggplot(xf, aes(mid, rate_ratio, colour = band, fill = band, shape = band)) +
  strip_2020(yf[1] / 10) +                                                     # a log scale has no zero
  geom_hline(yintercept = 1, colour = ref_col, linewidth = 0.6) +
  geom_ribbon(aes(ymin = rr_lo, ymax = rr_hi), alpha = 0.2, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 1.1) +
  geom_point(data = function(d) d[d$mid %% 5 == 0, ], size = 3.2, fill = "white", stroke = 1.1) +
  facet_wrap(~ panel, ncol = 3) +
  scale_colour_manual(values = age_cols) + scale_fill_manual(values = age_cols, guide = "none") + scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(breaks = seq(1985, 2025, 20)) +
  scale_y_log10(breaks = c(0.5, 1, 2), labels = num_label) +
  coord_cartesian(ylim = yf) +
  labs(x = NULL, y = "North:South rate ratio") + slide_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(1.4, "cm"))
save_fig(pf, "slide_rate_ratios_ages_25-49_and_50-74", wide)

# ---- g. the northern excess at ages 25-49 divided among nine cause groups, women and men -------------------------
# As chart 8a of script 10, from its table of three-year moving periods: each band is the gap from one cause as a
# percentage of the South's all-cause rate, so the bands add up to the line. Causes that add to the excess are stacked
# above zero and causes that narrow it below zero, in the same order. Colours and stack order as in script 10.
stack_g <- c("Cardiovascular", "Respiratory", "Cancer", "Other causes with dementia", "HIV", "Alcohol-related", "Drug-related", "Suicide", "Accidents")   # bottom first
band_cols  <- setNames(c("#6250D6", "#EB6834", "#1BAF7A", "#CFCEC6", "#6F6E69", "#EDA100", "#E87BA4", "#008300", "#2A78D6"), stack_g)
band_words <- setNames(c(stack_g[1:3], "Other causes", stack_g[5:8], "Accidents, without drug\nor alcohol poisoning"), stack_g)
mv <- read_csv(file.path(dir10, "excess_by_cause_group_moving.csv"), show_col_types = FALSE) %>%
  filter(ages == "25-49", sex %in% c("women", "men"), cause %in% c("All causes", stack_g)) %>%
  mutate(sex = factor(ifelse(sex == "women", "Women", "Men"), names(sex_cols)))
stopifnot(nrow(mv) == 43 * 2 * 10, setequal(mv$mid_year, 1982:2024), !anyNA(mv$excess_points), !anyNA(mv$sex))
adds_up <- mv %>% group_by(sex, mid_year) %>% summarise(d = sum(excess_points[cause != "All causes"]) - excess_points[cause == "All causes"], .groups = "drop")
stopifnot(all(abs(adds_up$d) < 0.1))                     # the nine groups count each death once, so the bands add up to the line
edges <- function(d) bind_rows(d %>% mutate(x = mid_year - 0.4999), d %>% mutate(x = mid_year + 0.4999))      # each period spans its middle year
sg <- mv %>% filter(cause != "All causes") %>% mutate(cause = factor(cause, stack_g)) %>% arrange(sex, mid_year, cause) %>%
  group_by(sex, mid_year) %>% mutate(top = cumsum(pmax(excess_points, 0)), base = top - pmax(excess_points, 0),
                                     low = cumsum(pmin(excess_points, 0)), roof = low - pmin(excess_points, 0)) %>% ungroup()
sg <- bind_rows(sg %>% transmute(sex, cause, side = "adds", mid_year, ymin = base, ymax = top),
                sg %>% transmute(sex, cause, side = "narrows", mid_year, ymin = low, ymax = roof)) %>%
  group_by(sex, cause, side) %>% filter(any(ymax > ymin)) %>% ungroup() %>% edges() %>% arrange(sex, cause, side, x)
tg <- mv %>% filter(cause == "All causes") %>% edges() %>% arrange(sex, x) %>% mutate(what = "All causes")
pg <- ggplot() +
  geom_ribbon(data = sg, aes(x, ymin = ymin, ymax = ymax, fill = cause, group = interaction(cause, side))) +
  geom_hline(yintercept = 0, colour = ink2, linewidth = 0.6) +
  geom_line(data = tg, aes(x, excess_points, linetype = what), colour = ink, linewidth = 1) +
  facet_wrap(~ sex, nrow = 1) +
  scale_fill_manual(values = band_cols, labels = band_words, breaks = rev(stack_g)) +
  scale_linetype_manual(values = c("All causes" = "solid")) +
  scale_x_continuous(breaks = seq(1985, 2025, 10), expand = expansion(add = 0.5)) +
  scale_y_continuous(breaks = seq(-10, 50, 10), labels = num_label) +
  labs(x = NULL, y = paste0("% of the South", apos, "s death rate")) + slide_theme +
  guides(fill = guide_legend(order = 1), linetype = guide_legend(order = 2)) +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(1.2, "cm"), legend.position = "right", legend.justification = "center",
        legend.key.width = unit(0.8, "cm"), legend.key.height = unit(0.62, "cm"))
save_fig(pg, "slide_northern_excess_by_cause_ages_25-49", full)

# ---- h. share of the gap from ten cause groups at four ages, 2023-25, women and men -------------------------------
# As chart 8c of script 10, with the ten groups that script 10 draws for the four age bands in place of the 18.
groups_h <- c("Drug-related", "Alcohol-related", "Suicide", "Accidents", "Cardiovascular", "Cancer", "Respiratory", dementia, "Other causes", "HIV")  # top to bottom
words_h  <- setNames(c(groups_h[1:7], "Dementia", "Other causes", "HIV"), groups_h)
bands_h  <- setNames(c(paste0("Ages 0", dash, "24"), paste0("Ages 25", dash, "49"), paste0("Ages 50", dash, "74"), "Ages 75+"),      # '75 and over' is too wide for its panel
                     c("0-24", "25-49", "50-74", "75 and over"))
sh <- read_csv(file.path(dir10, "excess_by_cause_group_periods.csv"), show_col_types = FALSE) %>%
  filter(period == "2023-25", sex %in% c("women", "men"), ages %in% names(bands_h), cause %in% groups_h)
stopifnot(nrow(sh) == 10 * 2 * 4, !anyNA(sh$share_of_gap_pct), !anyNA(sh$share_lo), !anyNA(sh$share_hi),
          all(sh$share_lo <= sh$share_of_gap_pct & sh$share_of_gap_pct <= sh$share_hi),
          all(abs(tapply(sh$share_of_gap_pct, paste(sh$sex, sh$ages), sum) - 100) < 0.5))      # the ten groups count each death once
sh <- sh %>% mutate(panel = factor(bands_h[ages], bands_h), sex = factor(ifelse(sex == "women", "Women", "Men"), names(sex_cols)),
                    y = match(cause, rev(groups_h)) + ifelse(sex == "Women", 0.18, -0.18))          # women above men
ph <- ggplot(sh, aes(share_of_gap_pct, y, colour = sex, shape = sex)) +
  geom_vline(xintercept = 0, colour = ref_col, linewidth = 0.6) +
  geom_linerange(aes(xmin = share_lo, xmax = share_hi), linewidth = 0.8, show.legend = FALSE) +
  geom_point(size = 3, fill = "white", stroke = 1.1) +
  facet_wrap(~ panel, nrow = 1, scales = "free_x") +
  scale_colour_manual(values = sex_cols) + scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(breaks = function(l) pretty(l, n = 3), labels = num_label) +
  scale_y_continuous(breaks = seq_along(groups_h), labels = rev(unname(words_h)), expand = expansion(add = 0.5)) +
  labs(x = paste0("Share of the North", dash, "South gap in 2023", dash, "25 (%)"), y = NULL) + slide_theme +
  theme(panel.grid.major.y = element_line(colour = hair, linewidth = 0.3), panel.spacing = unit(0.7, "cm"), axis.text.y = element_text(colour = ink))
save_fig(ph, "slide_share_of_gap_by_cause_and_age_2023-25", full)

# ---- i. the gap in life expectancy at birth from the same ten cause groups, 2023-25, women and men ------------------
# As chart 2d of script 15, with the ten groups of chart h in place of the 18.
lg <- read_csv(file.path(dir12, "gap_by_cause.csv"), show_col_types = FALSE) %>% filter(period == "2023-25", cause %in% groups_h)
le <- read_csv(file.path(dir12, "life_expectancy_by_period.csv"), show_col_types = FALSE) %>% filter(period == "2023-25")
stopifnot(nrow(lg) == 10 * 2, nrow(le) == 2, setequal(lg$sex, c("women", "men")), !anyNA(lg$years_lo), !anyNA(lg$years_hi),
          all(abs(tapply(lg$years, lg$sex, sum)[le$sex] - le$gap) < 0.02))      # the ten groups add up to the gap
ord_i <- lg %>% group_by(cause) %>% summarise(m = mean(years), .groups = "drop") %>% arrange(m) %>% pull(cause)      # largest at the top
lg <- lg %>% mutate(sex = factor(ifelse(sex == "women", "Women", "Men"), names(sex_cols)), y = match(cause, ord_i) + ifelse(sex == "Women", 0.18, -0.18))
pl <- ggplot(lg, aes(years, y, colour = sex, shape = sex)) +
  geom_vline(xintercept = 0, colour = ref_col, linewidth = 0.6) +
  geom_linerange(aes(xmin = years_lo, xmax = years_hi), linewidth = 0.8, show.legend = FALSE) +
  geom_point(size = 3.2, fill = "white", stroke = 1.1) +
  scale_colour_manual(values = sex_cols) + scale_shape_manual(values = c(16, 21)) +
  scale_x_continuous(breaks = seq(0, 0.6, 0.1), labels = function(v) formatC(v, format = "f", digits = 1), expand = expansion(mult = c(0.03, 0.05))) +
  scale_y_continuous(breaks = seq_along(ord_i), labels = unname(words_h[ord_i]), expand = expansion(add = 0.5)) +
  labs(x = "Years of the gap in life expectancy", y = NULL) + slide_theme +
  theme(panel.grid.major.y = element_line(colour = hair, linewidth = 0.3), axis.text.y = element_text(colour = ink))
save_fig(pl, "slide_life_expectancy_gap_by_cause_2023-25", narrow)

# ---- notes, as text ---------------------------------------------------------------------------------------
src <- "Sources: ONS death registrations, extract of December 2026, in which each death is counted in one cause group; ONS mid-year population estimates."
notes <- c(
  "slide_northern_excess_ages_25-49",
  paste0("Northern excess in the death rate at ages 25", dash, "49, all causes, persons: 100 x (rate ratio ", minus, " 1), with the rate ratio from Poisson models of deaths on area, five-year age group and sex",
         " (script 11), for three-year moving periods drawn at their middle year. The band is the 95% confidence interval; the grey strip marks 2020", dash, "22. The South includes London."),
  "",
  "slide_death_rates_by_area_ages_25-49",
  paste0("Death rates at ages 25", dash, "49, all causes, persons, by single year, directly age-standardised to the 2013 European Standard Population within the age band (script 11).",
         " Bands are 95% confidence intervals; the grey strip marks 2020", dash, "22."),
  "",
  "slide_share_of_gap_by_cause_ages_25-49",
  paste0("Share of the North", dash, "South gap at ages 25", dash, "49, persons: the gap in directly standardised death rates from each cause as a percentage of the gap from all causes",
         " (script 10), with 95% confidence intervals from 10,000 simulated sets of deaths. The nine groups count each death once, so the shares add up to 100 in each period;",
         " a cause with a lower rate in the North has a negative share. Other causes are diabetes, dementia, digestive disease, other mental, behavioural and neurological conditions,",
         " genitourinary disease, ill-defined causes, other external causes, COVID-19 and all other causes. The South includes London."),
  "",
  "slide_cohort_effects",
  paste0("Ratio of the North:South rate ratio to that of people born 1956", dash, "65, from the age-period-cohort models of script 15 (1996", dash, "2025; drug-related deaths and suicide at ages 15",
         dash, "64, alcohol-related deaths at ages 25", dash, "64). A steady trend cannot be divided between period and cohort and is given to cohort. Lines are 95% confidence intervals,",
         " which allow for overdispersion. The South includes London."),
  "",
  "slide_cardiovascular_rate_ratio_ages_25-49",
  paste0("North:South rate ratio for cardiovascular disease at ages 25", dash, "49, persons, from Poisson models of deaths on area, five-year age group and sex (script 11),",
         " for three-year moving periods drawn at their middle year. The band is the 95% confidence interval; the grey strip marks 2020", dash, "22. The South includes London."),
  "",
  "slide_rate_ratios_ages_25-49_and_50-74",
  paste0("North:South rate ratio at ages 25", dash, "49 and 50", dash, "74, persons, from Poisson models of deaths on area, five-year age group and sex (script 11), for three-year moving periods",
         " drawn at their middle year, on a log scale. Bands are 95% confidence intervals; the grey strip marks 2020", dash, "22. The South includes London."),
  "",
  "slide_northern_excess_by_cause_ages_25-49",
  paste0("Northern excess at ages 25", dash, "49, women and men: the gap between the North", apos, "s and the South", apos, "s death rates, directly age-standardised to the 2013 European",
         " Standard Population within the age band, as a percentage of the South", apos, "s rate (script 10), for three-year moving periods. Each band is the gap from one cause",
         " as a percentage of the South", apos, "s all-cause rate, so the bands add up to the line; causes with a lower rate in the North are drawn below zero. Other causes",
         " are diabetes, dementia, digestive disease, other mental, behavioural and neurological conditions, genitourinary disease, ill-defined causes, other external causes,",
         " COVID-19 and all other causes. The South includes London."),
  "",
  "slide_share_of_gap_by_cause_and_age_2023-25",
  paste0("Share of the North", dash, "South gap in 2023", dash, "25 from ten cause groups at four ages, women and men: the gap in directly standardised death rates from each",
         " group as a percentage of the gap from all causes (script 10), with 95% confidence intervals from 10,000 simulated sets of deaths. The ten groups count each death",
         " once, so the shares add up to 100 in each panel; scales differ between panels. Dementia includes Alzheimer", apos, "s disease. Other causes are diabetes, digestive",
         " disease, other mental, behavioural and neurological conditions, genitourinary disease, ill-defined causes, other external causes, COVID-19 and all other causes.",
         " The South includes London."),
  "",
  "slide_life_expectancy_gap_by_cause_2023-25",
  paste0("Years of the gap in life expectancy at birth between North and South in 2023", dash, "25 from the ten cause groups of chart h, women and men: abridged life tables,",
         " Arriaga", apos, "s method (the mean of its two directions) to divide the gap among age groups, and within each age group a division among causes in proportion",
         " to their part of the difference in death rates (script 12). Lines are 95% confidence intervals from 2,000 simulated sets of deaths. The groups add up to",
         " the gap. The South includes London."),
  "", src)
writeLines(enc2utf8(notes), file.path(outdir, "slide_chart_notes.txt"), useBytes = TRUE)
cat("Files written to", normalizePath(outdir), "\n"); print(list.files(outdir))
