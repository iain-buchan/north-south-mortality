# =====================================================================
# North-South divide in English mortality by cause of death, 1981-2025
# Script 19 of 19: seven charts of the regions and of year of occurrence drawn for slides, each at the
#                 size it takes on a 16:9 slide, with no text smaller than 18 points
#
# Iain Buchan, 17 Dec 2026. Exploratory work in progress; not peer reviewed.
#
# Why
#   Script 16 draws nine of the main charts at the size they are shown on a slide. Scripts 17 and 18
#   came after it, and their charts are sized for a journal page. This script draws their main
#   results at the size they are shown on a 16:9 slide (13.33 x 7.5 inches), in the style of script 16.
#
# What it does
#   Draws seven charts from tables written by scripts 17 and 18; no model is fitted here.
#   j  the excess of each northern region over the South at ages 25-49, all causes, in three-year
#      moving periods, with the North as a whole for comparison
#   k  excess deaths a year at ages 25-49 in each northern region, 1991-2000 and 2023-25
#   l  the excess of each northern region at ages 25-49 in 2023-25 divided among nine cause groups,
#      women and men
#   m  death rates at ages 25-49 in the nine regions, all causes, in three-year moving periods
#   n  the northern excess at ages 25-49, all causes, by year of registration and by year of
#      occurrence, in three-year moving periods
#   o  deaths at ages 25-49 that had occurred but were not yet registered at the end of each year,
#      in days of deaths: all causes, drug-related deaths and suicide, in the North, the South
#      outside London, and London
#   p  death rates at ages 25-49 in the nine regions, all causes, in 1981-90 and 2023-25, as two maps
#      on one colour scale of five classes, with the rate printed on each region as a whole number
#   Persons, except in chart l. The South includes London, except in chart o. The excess of charts j
#   and n is 100 x (rate ratio - 1), with the rate ratio from the Poisson model of the 2026 paper;
#   in chart l, as in scripts 10 and 18, each band is the gap in directly standardised death rates
#   from one cause as a percentage of the South's all-cause rate. Excess deaths are those of script
#   18, observed minus expected at the South's rates in each age group and sex; chart k divides the
#   total of each period, and its 95% limits, by the number of years in the period. The maps of
#   chart p are drawn from the outlines of the regions published by ONS; each rate is printed
#   where its region has most room for it, and London's beside the map.
#
# Inputs
#   output/regions              by_region_moving.csv, by_region_periods.csv and rates_by_region.csv, written by script 18
#   output/year_of_occurrence   model_excess_by_year_and_basis.csv and registered_and_occurred_by_year.csv, written by script 17
#   data/ons_region_boundaries_december_2025_buc.csv   the outlines of the nine regions: 'Regions (December 2025)
#       Boundaries EN BUC' of the ONS Open Geography Portal, generalised to 500 m and clipped to the coastline,
#       in metres on the British National Grid; pulled by data/ons_region_boundaries_browser.js on 17 December 2026.
#       Source: Office for National Statistics licensed under the Open Government Licence v.3.0.
#       Contains OS data (c) Crown copyright and database right 2026.
#
# Outputs (written to ./output/slide_charts, beside the charts of script 16), each chart as .svg and .png
#   slide_excess_by_region_ages_25-49                          12.33 x 3.95 inches
#   slide_excess_deaths_by_region_ages_25-49                   7.55 x 5.35
#   slide_excess_by_cause_and_region_2023-25                   12.33 x 5.35
#   slide_death_rates_by_region_ages_25-49                     12.33 x 5.35
#   slide_excess_by_registration_and_occurrence_ages_25-49     7.55 x 5.35
#   slide_registration_backlog_ages_25-49                      12.33 x 3.95
#   slide_death_rates_by_region_maps_ages_25-49                12.33 x 5.35
#   slide_chart_notes_regions_and_occurrence.txt               what each chart shows, as text to set beside it
#   The charts carry no title or caption, so that these can be set as text on the slide, and no estimate
#   except the rates printed on the maps.
#
# Needs: dplyr, readr, ggplot2 (3.4.0 or later), svglite (installed automatically if absent).
# About ten seconds.
# =====================================================================

pkgs <- c("dplyr", "readr", "ggplot2", "svglite")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))
stopifnot(packageVersion("ggplot2") >= "3.4.0")
if (!isTRUE(l10n_info()[["UTF-8"]]))                     # the minus signs and dashes in the labels need a UTF-8 locale
  for (loc in c("en_GB.UTF-8", "C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break

# ---- configuration ---------------------------------------------------
dir17    <- file.path("output", "year_of_occurrence")                # written by script 17
dir18    <- file.path("output", "regions")                           # written by script 18
boundaries <- file.path("data", "ons_region_boundaries_december_2025_buc.csv")      # the outlines of the nine regions, from ONS
outdir   <- file.path("output", "slide_charts")
fig_font <- "Arial"
pt       <- 18                                           # the smallest text on any chart, in points, at the size it is shown
narrow   <- c(7.55, 5.35)                                # a chart beside a column of text on a 13.33 x 7.5 inch slide
wide     <- c(12.33, 3.95)                               # a chart across the slide, with two short paragraphs below it
full     <- c(12.33, 5.35)                               # a chart across the slide, with one line of notes below it
north_regions <- c("North East", "North West", "Yorkshire and The Humber", "East Midlands", "West Midlands")
south_regions <- c("East of England", "South East", "South West", "London")
area_cols <- c("North" = "#EB6834", "South outside London" = "#2A78D6", "London" = "#1BAF7A")       # colours as in scripts 15 and 16
ink <- "#0B0B0B"; ink2 <- "#52514E"; hair <- "#E1E0D9"; shade <- "#F0EFEC"; ref_col <- "#C3C2B7"
excess_col <- "#EB6834"; occ_col <- "#6250D6"                                                      # the North, and year of occurrence as in script 17
minus <- intToUtf8(8722); dash <- intToUtf8(8211); apos <- intToUtf8(8217); copyright <- intToUtf8(169)
period_cols <- setNames(c("#1F2F46", "#B9C3CF"), paste0(c("2023", "1991"), dash, c("25", "2000")))    # dark for now, light for then, as in script 16

inputs <- c(file.path(dir18, c("by_region_moving.csv", "by_region_periods.csv", "rates_by_region.csv")),
            file.path(dir17, c("model_excess_by_year_and_basis.csv", "registered_and_occurred_by_year.csv")))
for (f in inputs) if (!file.exists(f)) stop("Run scripts 17 and 18 first: ", f, " is missing.")
if (!file.exists(boundaries)) stop(boundaries, " is missing.")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

# ---- fonts and files, as in script 16 ----------------------------------------------------------------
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
# on the element it applies to, and the style sheet is removed (as in scripts 4, 5, 15 and 16).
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
        legend.text = element_text(size = pt), strip.text = element_text(face = "bold", hjust = 0, vjust = 0, colour = ink, size = pt + 2, lineheight = 0.9),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = hair, linewidth = 0.4),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.key.width = unit(1.6, "cm"),
        legend.margin = margin(0, 0, 0, 0), plot.margin = margin(8, 16, 8, 8))
span_label <- function(v) sub("-", dash, v, fixed = TRUE)
num_label  <- function(v) sub("-", minus, formatC(v, format = "g"), fixed = TRUE)
strip_2020 <- function(lo) annotate("rect", xmin = 2019.5, xmax = 2022.5, ymin = lo, ymax = Inf, fill = shade)      # the pandemic years
two_lines  <- function(v) sub(" and The Humber", " and\nThe Humber", v, fixed = TRUE)                                  # the longest name on two lines

by_moving  <- read_csv(file.path(dir18, "by_region_moving.csv"), show_col_types = FALSE)
by_periods <- read_csv(file.path(dir18, "by_region_periods.csv"), show_col_types = FALSE)

# ---- j. the excess of each northern region over the South at ages 25-49, all causes ---------------------------------
xj <- by_moving %>% filter(cause == "All causes", sex == "persons", ages == "25-49", area %in% c(north_regions, "North"))
stopifnot(nrow(xj) == 43 * 6, setequal(xj$mid_year, 1982:2024), !anyNA(xj$model_excess_pct), !anyNA(xj$model_lo), !anyNA(xj$model_hi),
          all(xj$model_lo <= xj$model_excess_pct & xj$model_excess_pct <= xj$model_hi))
rj <- xj %>% filter(area != "North") %>% mutate(panel = factor(two_lines(area), two_lines(north_regions)), what = "The region")
nj <- bind_rows(lapply(north_regions, function(r) xj %>% filter(area == "North") %>% mutate(panel = factor(two_lines(r), two_lines(north_regions)), what = "The North as a whole")))
pj <- ggplot(rj, aes(mid_year, model_excess_pct)) +
  strip_2020(-Inf) +
  geom_hline(yintercept = 0, colour = ref_col, linewidth = 0.6) +
  geom_ribbon(aes(ymin = model_lo, ymax = model_hi), fill = excess_col, alpha = 0.22) +
  geom_line(data = nj, aes(colour = what), linewidth = 1) +
  geom_line(aes(colour = what), linewidth = 1.3) +
  facet_wrap(~ panel, nrow = 1) +
  scale_colour_manual(values = c("The region" = excess_col, "The North as a whole" = ink2), breaks = c("The region", "The North as a whole")) +
  scale_x_continuous(breaks = c(1990, 2010)) +
  scale_y_continuous(breaks = seq(-20, 100, 20), labels = num_label) +
  labs(x = NULL, y = "Excess over the South (%)") + slide_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(0.75, "cm"))
save_fig(pj, "slide_excess_by_region_ages_25-49", wide)

# ---- k. excess deaths a year at ages 25-49 in each northern region, 1991-2000 and 2023-25 ----------------------------
years_in <- c("1991-2000" = 10, "2023-25" = 3)
xk <- by_periods %>% filter(cause == "All causes", sex == "persons", ages == "25-49", period %in% names(years_in), area %in% c(north_regions, "North"))
stopifnot(nrow(xk) == 2 * 6, !anyNA(xk$excess_deaths), !anyNA(xk$excess_lo), !anyNA(xk$excess_hi),
          all(abs(tapply(xk$excess_deaths[xk$area != "North"], xk$period[xk$area != "North"], sum) - tapply(xk$excess_deaths[xk$area == "North"], xk$period[xk$area == "North"], sum)) < 0.31))      # the five regions add up to the North
xk <- xk %>% filter(area != "North") %>%
  mutate(n = unname(years_in[period]), a_year = excess_deaths / n, lo = excess_lo / n, hi = excess_hi / n,
         region = factor(two_lines(area), rev(two_lines(north_regions))), period = factor(span_label(period), names(period_cols)))
pk <- ggplot(xk, aes(a_year, region, fill = period)) +
  geom_vline(xintercept = 0, colour = ref_col, linewidth = 0.6) +
  geom_col(position = position_dodge(width = 0.82), width = 0.78) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", position = position_dodge(width = 0.82), width = 0.35, colour = ink, linewidth = 0.6) +
  scale_fill_manual(values = period_cols, breaks = rev(names(period_cols))) +
  scale_x_continuous(breaks = seq(0, 1200, 400), labels = function(v) format(v, big.mark = ",", trim = TRUE), expand = expansion(mult = c(0.02, 0.04))) +
  labs(x = "Excess deaths a year", y = NULL) + slide_theme +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink, lineheight = 0.9))
save_fig(pk, "slide_excess_deaths_by_region_ages_25-49", narrow)

# ---- l. the excess of each northern region in 2023-25 divided among nine cause groups, women and men ------------------
# As the second chart of script 18. Causes that add to the excess are stacked to the right of zero and causes with a
# lower rate in the region to the left. Colours and order as in chart g of script 16.
stack_l <- c("Cardiovascular", "Respiratory", "Cancer", "Other causes with dementia", "HIV", "Alcohol-related", "Drug-related", "Suicide", "Accidents")   # nearest zero first
band_cols  <- setNames(c("#6250D6", "#EB6834", "#1BAF7A", "#CFCEC6", "#6F6E69", "#EDA100", "#E87BA4", "#008300", "#2A78D6"), stack_l)
band_words <- setNames(c(stack_l[1:3], "Other causes", stack_l[5:8], "Accidents, without drug\nor alcohol poisoning"), stack_l)
rows_l <- c(north_regions, "North")
ypos   <- setNames(c(rev(seq_along(north_regions)) + 1.35, 1), rows_l)      # the five regions from the top, and the North as a whole below them, set a little apart
xl <- by_periods %>% filter(period == "2023-25", ages == "25-49", sex %in% c("women", "men"), area %in% rows_l, cause %in% c("All causes", stack_l)) %>%
  mutate(sex = factor(ifelse(sex == "women", "Women", "Men"), c("Women", "Men")), y = unname(ypos[area]))
stopifnot(nrow(xl) == 2 * length(rows_l) * 10, !anyNA(xl$excess_points), !anyNA(xl$y))
adds_up <- xl %>% group_by(sex, area) %>% summarise(d = sum(excess_points[cause != "All causes"]) - excess_points[cause == "All causes"], .groups = "drop")
stopifnot(all(abs(adds_up$d) < 0.1))                     # the nine groups count each death once, so the bands add up to the gap from all causes
sl <- xl %>% filter(cause != "All causes") %>% mutate(cause = factor(cause, stack_l)) %>% arrange(sex, y, cause) %>%
  group_by(sex, y) %>% mutate(right = cumsum(pmax(excess_points, 0)), from = right - pmax(excess_points, 0),
                              left = cumsum(pmin(excess_points, 0)), to = left - pmin(excess_points, 0)) %>% ungroup()
sl <- bind_rows(sl %>% filter(excess_points > 0) %>% transmute(sex, y, cause, lo = from, hi = right),
                sl %>% filter(excess_points < 0) %>% transmute(sex, y, cause, lo = left, hi = to))
tl <- xl %>% filter(cause == "All causes") %>% mutate(what = "All causes")
pl <- ggplot() +
  geom_rect(data = sl, aes(xmin = lo, xmax = hi, ymin = y - 0.36, ymax = y + 0.36, fill = cause)) +
  geom_vline(xintercept = 0, colour = ink2, linewidth = 0.6) +
  geom_point(data = tl, aes(excess_points, y, shape = what), colour = ink, size = 4, stroke = 1.6) +
  facet_wrap(~ sex, nrow = 1) +
  scale_fill_manual(values = band_cols, labels = band_words, breaks = stack_l) +
  scale_shape_manual(values = c("All causes" = 4)) +
  scale_x_continuous(breaks = seq(0, 80, 20), labels = num_label) +
  scale_y_continuous(breaks = unname(ypos), labels = c(two_lines(north_regions), "The North\nas a whole"), expand = expansion(add = 0.55)) +
  labs(x = paste0("% of the South", apos, "s death rate"), y = NULL) + slide_theme +
  guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2)) +
  theme(panel.grid.major.y = element_blank(), panel.spacing = unit(1, "cm"), axis.text.y = element_text(colour = ink, lineheight = 0.9),
        legend.position = "right", legend.justification = "center", legend.key.width = unit(0.8, "cm"), legend.key.height = unit(0.62, "cm"))
save_fig(pl, "slide_excess_by_cause_and_region_2023-25", full)

# ---- m. death rates at ages 25-49 in the nine regions, all causes ---------------------------------------------------
# One line for each region, named at its right-hand end in black, for legibility. Names that would overlap are moved
# apart and joined to their lines. The North East and London, the highest and the lowest in 2023-25, are drawn more heavily.
xm <- read_csv(file.path(dir18, "rates_by_region.csv"), show_col_types = FALSE) %>%
  filter(cause == "All causes", sex == "persons", ages == "25-49", n_years == 3, area %in% c(north_regions, south_regions)) %>%
  mutate(mid = as.numeric(substr(period, 1, 4)) + 1,
         part = factor(ifelse(area %in% north_regions, "North", ifelse(area == "London", "London", "South outside London")), names(area_cols)))
stopifnot(nrow(xm) == 43 * 9, setequal(xm$mid, 1982:2024), !anyNA(xm$rate), !anyNA(xm$part))
apart <- function(y, gap) {                              # moves values apart until none is closer than 'gap' to the next, shifting each pair equally
  o <- order(y); v <- y[o]
  for (k in 1:500) {
    moved <- FALSE
    for (i in seq_len(length(v) - 1)) if (v[i + 1] - v[i] < gap - 1e-9) { d <- (gap - (v[i + 1] - v[i])) / 2; v[i] <- v[i] - d; v[i + 1] <- v[i + 1] + d; moved <- TRUE }
    if (!moved) break
  }
  stopifnot(!moved); y[o] <- v; y
}
ends <- xm %>% filter(mid == 2024) %>% mutate(label_y = apart(rate, 14.5))      # a line of 18-point text is about 14 on this scale
stopifnot(nrow(ends) == 9, all(ends$label_y > 5))
heavy <- c("North East", "London")
pm <- ggplot(xm, aes(mid, rate, group = area, colour = part)) +
  strip_2020(-Inf) +
  geom_line(data = function(d) d[!d$area %in% heavy, ], linewidth = 0.9, alpha = 0.85) +
  geom_line(data = function(d) d[d$area %in% heavy, ], linewidth = 1.9) +
  geom_segment(data = ends, aes(x = 2024.25, xend = 2025.15, y = rate, yend = label_y), linewidth = 0.5, show.legend = FALSE) +
  geom_text(data = ends, aes(x = 2025.4, y = label_y, label = area), colour = ink, hjust = 0, size = pt / .pt, family = fig_font, show.legend = FALSE) +
  scale_colour_manual(values = area_cols, labels = c("Regions of the North", "Regions of the South outside London", "London")) +
  scale_x_continuous(breaks = seq(1985, 2025, 10), expand = expansion(add = c(0.8, 0.3))) +
  scale_y_continuous(limits = c(0, NA), breaks = seq(0, 200, 50), expand = expansion(mult = c(0, 0.04))) +
  coord_cartesian(xlim = c(1982, 2024), clip = "off") +
  labs(x = NULL, y = "Deaths per 100,000 a year") + slide_theme +
  guides(colour = guide_legend(nrow = 1, override.aes = list(linewidth = 1.4, alpha = 1))) +
  theme(panel.grid.major.x = element_blank(), plot.margin = margin(8, 262, 8, 8))      # room at the right for the names
save_fig(pm, "slide_death_rates_by_region_ages_25-49", full)

# ---- n. the northern excess at ages 25-49 by year of registration and by year of occurrence ---------------------------
basis_words <- c("by year of registration" = "Year of registration", "by year of occurrence" = "Year of occurrence")
basis_cols  <- setNames(c(ink2, occ_col), unname(basis_words))
xn <- read_csv(file.path(dir17, "model_excess_by_year_and_basis.csv"), show_col_types = FALSE, na = "") %>%
  filter(n_years == 3, sex == "persons", ages == "25-49", cause == "All causes") %>%
  mutate(mid = as.numeric(substr(period, 1, 4)) + 1, basis = factor(unname(basis_words[basis]), unname(basis_words)))
stopifnot(nrow(xn) == 2 * 43, !anyNA(xn$basis), !anyNA(xn$model_excess_pct), !anyNA(xn$model_lo), !anyNA(xn$model_hi),
          sum(xn$occurrence_data %in% "complete") == 40, sum(xn$occurrence_data %in% "nearly complete") == 1)
whole_n <- xn %>% filter(basis == "Year of registration" | occurrence_data %in% "complete")      # by occurrence, the line stops at 2020-22
near_n  <- xn %>% filter(occurrence_data %in% "nearly complete")                                    # 2021-23: deaths of 2023 had two years to be registered
stopifnot(max(whole_n$mid[whole_n$basis == "Year of occurrence"]) == 2021, near_n$mid == 2022)
pn <- ggplot(whole_n, aes(mid, model_excess_pct, colour = basis, fill = basis)) +
  strip_2020(-Inf) +
  geom_hline(yintercept = 0, colour = ref_col, linewidth = 0.6) +
  geom_ribbon(aes(ymin = model_lo, ymax = model_hi), alpha = 0.18, colour = NA, show.legend = FALSE) +
  geom_line(data = function(d) d[d$basis == "Year of registration", ], linewidth = 1.7) +
  geom_line(data = function(d) d[d$basis == "Year of occurrence", ], linewidth = 1.1) +
  geom_linerange(data = near_n, aes(ymin = model_lo, ymax = model_hi), linewidth = 0.8, show.legend = FALSE) +
  geom_point(data = near_n, shape = 21, fill = "white", size = 3.6, stroke = 1.3, show.legend = FALSE) +
  scale_colour_manual(values = basis_cols) + scale_fill_manual(values = basis_cols, guide = "none") +
  scale_x_continuous(breaks = seq(1985, 2025, 10)) +
  scale_y_continuous(breaks = seq(0, 60, 10), expand = expansion(mult = c(0, 0.04))) + expand_limits(y = 0) +
  labs(x = NULL, y = "Northern excess in the death rate (%)") + slide_theme +
  guides(colour = guide_legend(nrow = 1, override.aes = list(linewidth = 1.4))) +
  theme(panel.grid.major.x = element_blank())
save_fig(pn, "slide_excess_by_registration_and_occurrence_ages_25-49", narrow)

# ---- o. deaths awaiting registration at the end of each year, in days of deaths ------------------------------------------
causes_o <- c("All causes", "Drug-related", "Suicide")
xo <- read_csv(file.path(dir17, "registered_and_occurred_by_year.csv"), show_col_types = FALSE, na = "") %>%
  filter(sex == "persons", ages == "25-49", cause %in% causes_o, area %in% c("North", "SouthXL", "London"), backlog_measure == "complete") %>%
  mutate(area = factor(ifelse(area == "SouthXL", "South outside London", area), names(area_cols)), panel = factor(cause, causes_o))
stopifnot(nrow(xo) == 3 * 3 * 42, setequal(xo$year, 1981:2022), !anyNA(xo$backlog_days), !anyNA(xo$area), all(xo$backlog_days >= 0))
po <- ggplot(xo, aes(year, backlog_days, colour = area, shape = area)) +
  strip_2020(-Inf) +
  geom_line(linewidth = 1.1) +
  geom_point(data = function(d) d[d$year %% 5 == 0, ], size = 3.2, fill = "white", stroke = 1.1) +
  facet_wrap(~ panel, ncol = 3) +
  scale_colour_manual(values = area_cols) + scale_shape_manual(values = c(16, 21, 24)) +
  scale_x_continuous(breaks = seq(1985, 2025, 20)) +
  scale_y_continuous(limits = c(0, NA), breaks = seq(0, 400, 100), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Backlog (days of deaths)") + slide_theme +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(1.4, "cm")) + guides(colour = guide_legend(nrow = 1))
save_fig(po, "slide_registration_backlog_ages_25-49", wide)

# ---- p. death rates at ages 25-49 in the nine regions, 1981-90 and 2023-25, as two maps -------------------------------
# One colour scale for both maps, in five classes of 20 deaths per 100,000; the rate is printed on each region as a
# whole number, and the regions are named beside the first map. The outlines are those of the ONS Open Geography
# Portal (data/ons_region_boundaries_december_2025_buc.csv), in kilometres on the British National Grid.
ons_km2 <- c("North East" = 8597.12, "North West" = 14163.96, "Yorkshire and The Humber" = 15419.34, "East Midlands" = 15659.18, "West Midlands" = 13001.65,
             "East of England" = 19128.73, "London" = 1578.60, "South East" = 19096.00, "South West" = 23833.61)      # the area that ONS records for each region, km2
bd <- read_csv(boundaries, col_types = "cciiidd") %>% arrange(code, part, ring, point)
shoelace <- function(x, y) abs(sum(x[-length(x)] * y[-1] - x[-1] * y[-length(y)])) / 2
rings <- bd %>% group_by(region, part, ring) %>%
  summarise(closed = easting[1] == easting[n()] && northing[1] == northing[n()], km2 = shoelace(easting, northing) / 1e6, .groups = "drop")
stopifnot(setequal(bd$region, names(ons_km2)), all(bd$ring == 1), all(rings$closed),                      # nine regions, no holes, every ring closed,
          all(abs(tapply(rings$km2, rings$region, sum)[names(ons_km2)] - ons_km2) < 0.05))                # and the area of each region as ONS records it

# Where each rate is printed: in the region's largest part, at the middle of the largest box of the shape of the printed
# number (2.3 times as wide as it is tall) that holds no point of the outline. The outline is first filled in with a point
# at least every kilometre, and the middle is looked for on a grid of 2 km from north to south.
inside_ring <- function(px, py, x, y) {                  # even-odd rule
  hit <- rep(FALSE, length(px))
  for (i in seq_len(length(x) - 1)) hit <- xor(hit, ((y[i] > py) != (y[i + 1] > py)) & (px < (x[i + 1] - x[i]) * (py - y[i]) / (y[i + 1] - y[i]) + x[i]))
  hit
}
filled_in <- function(x, y, every = 1000) {              # the ring with points added along each side, so that none is more than 'every' metres from the next
  n <- pmax(1, ceiling(sqrt(diff(x)^2 + diff(y)^2) / every))
  k <- rep(seq_along(n), n); f <- (sequence(n) - 1) / n[k]
  data.frame(x = x[k] + f * (x[k + 1] - x[k]), y = y[k] + f * (y[k + 1] - y[k]))
}
wide <- 2.3                                              # a three-figure number in bold is about 2.3 times as wide as it is tall; at the size of this chart it is about 54 km by 23 km
largest <- rings %>% group_by(region) %>% slice_max(km2, n = 1, with_ties = FALSE) %>% select(region, part)
centre  <- bd %>% inner_join(largest, by = c("region", "part")) %>% group_by(region) %>%
  group_modify(function(d, ...) {
    g <- expand.grid(px = seq(min(d$easting), max(d$easting), by = 2000), py = seq(min(d$northing), max(d$northing), by = 2000))
    g <- g[inside_ring(g$px, g$py, d$easting, d$northing), ]
    o <- filled_in(d$easting, d$northing)
    half <- rep(Inf, nrow(g))                            # half the height of the largest such box around each grid point
    for (i in seq_len(nrow(o))) half <- pmin(half, pmax(abs(g$px - o$x[i]) / wide, abs(g$py - o$y[i])))
    data.frame(cx = g$px[which.max(half)] / 1000, cy = g$py[which.max(half)] / 1000, half_height_km = max(half) / 1000)
  }) %>% ungroup()
stopifnot(nrow(centre) == 9, all(centre$half_height_km[centre$region != "London"] > 13))      # room for a number 26 km tall and 60 km wide in every region but London

map_periods <- c("1981-90", "2023-25"); apart_km <- 640                           # the second map is drawn 640 km to the east of the first
breaks <- seq(80, 180, 20); class_words <- paste0(head(breaks, -1), dash, breaks[-1] - 1)
class_cols <- setNames(c("#D5DDE8", "#A9B8CB", "#7B90AC", "#4C6386", "#1F2F46"), class_words)      # one hue, light to dark
xp <- read_csv(file.path(dir18, "rates_by_region.csv"), show_col_types = FALSE) %>%
  filter(cause == "All causes", sex == "persons", ages == "25-49", period %in% map_periods, area %in% names(ons_km2)) %>%
  transmute(region = area, period, rate, east = apart_km * (match(period, map_periods) - 1),
            class = cut(rate, breaks, labels = class_words, right = FALSE), shown = round(rate),
            ink_on = ifelse(as.integer(class) >= 4, "#FFFFFF", ink)) %>%
  left_join(centre, by = "region")
stopifnot(nrow(xp) == 18, !anyNA(xp$rate), !anyNA(xp$class), !anyNA(xp$cx),
          all(cut(xp$shown, breaks, labels = class_words, right = FALSE) == xp$class))                 # the number printed lies in the class drawn
shapes <- bind_rows(lapply(map_periods, function(p) bd %>% mutate(period = p))) %>% left_join(xp %>% select(region, period, east, class), by = c("region", "period")) %>%
  mutate(x = easting / 1000 + east, y = northing / 1000)
# London is too small to hold its number, so the number stands in the sea to the east and a line joins it to London.
london  <- xp %>% filter(region == "London") %>% mutate(lx = cx + east + 150, ly = cy - 22)
printed <- xp %>% filter(region != "London")
named <- data.frame(region = c("North East", "Yorkshire and\nThe Humber", "East Midlands", "East of England", "South East", "South West", "West Midlands", "North West", "London"),
                    x = c(455, 562, 574, 668, 478, 300, 308, 284, NA), y = c(602, 452, 374, 287, 60, 186, 300, 482, NA), hjust = c(0, 0, 0, 0, 0, 1, 1, 1, 0))
named$x[9] <- london$lx[london$east == 0]; named$y[9] <- london$ly[london$east == 0] - 36             # 'London' under its number, beside the first map
titles <- data.frame(x = 90 + apart_km * 0:1, y = 640, label = span_label(map_periods))
keys <- data.frame(class = factor(rev(class_words), class_words), xmin = apart_km + 600, xmax = apart_km + 644, ymax = 578 - 40 * 0:4, ymin = 578 - 40 * 1:5)      # the key, over the sea north-east of the second map
pp <- ggplot() +
  geom_polygon(data = shapes, aes(x, y, group = interaction(period, region, part), fill = class), colour = "#FFFFFF", linewidth = 0.3) +
  geom_segment(data = london, aes(x = cx + east + 14, y = cy - 3, xend = lx - 8, yend = ly + 2), colour = ink, linewidth = 0.5) +
  geom_text(data = printed, aes(cx + east, cy, label = shown, colour = ink_on), fontface = "bold", size = pt / .pt, family = fig_font) +
  geom_text(data = london, aes(lx, ly, label = shown), colour = ink, fontface = "bold", hjust = 0, size = pt / .pt, family = fig_font) +
  geom_text(data = named, aes(x, y, label = region, hjust = hjust), colour = ink, size = pt / .pt, family = fig_font, lineheight = 0.9) +
  geom_text(data = titles, aes(x, y, label = label), colour = ink, fontface = "bold", hjust = 0, size = (pt + 2) / .pt, family = fig_font) +
  geom_rect(data = keys, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = class), colour = "#FFFFFF", linewidth = 0.6) +
  geom_text(data = keys, aes(xmax + 12, (ymin + ymax) / 2, label = class), colour = ink, hjust = 0, size = pt / .pt, family = fig_font) +
  annotate("text", x = apart_km + 600, y = 596, label = "Deaths per 100,000\na year", colour = ink, hjust = 0, vjust = 0, lineheight = 0.95, size = pt / .pt, family = fig_font) +
  scale_fill_manual(values = class_cols, guide = "none") +
  scale_colour_identity() +
  coord_fixed(xlim = c(75, apart_km + 880), ylim = c(0, 665), expand = FALSE, clip = "off") +
  slide_theme +
  theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid.major = element_blank())
save_fig(pp, "slide_death_rates_by_region_maps_ages_25-49", full)

# ---- notes, as text ---------------------------------------------------------------------------------------
src <- paste0("Sources: ONS death registrations by region, and by year of registration and of occurrence (tables of December 2026), in which each death is counted in one",
              " cause group; ONS mid-year population estimates.")
south_is <- "The South is the East of England, the South East, the South West and London."
notes <- c(
  "slide_excess_by_region_ages_25-49",
  paste0("Excess of each northern region over the South in the death rate at ages 25", dash, "49, all causes, persons: 100 x (rate ratio ", minus, " 1), with the rate ratio from Poisson",
         " models of deaths on area, five-year age group and sex (script 18), for three-year moving periods drawn at their middle year. The band is the 95% confidence interval;",
         " the grey line is the North as a whole, and the grey strip marks 2020", dash, "22. ", south_is),
  "",
  "slide_excess_deaths_by_region_ages_25-49",
  paste0("Excess deaths a year at ages 25", dash, "49, all causes, persons: the deaths registered in the region minus those expected at the South", apos, "s death rates in each five-year",
         " age group and sex (script 18), divided by the number of years in the period. Lines are 95% confidence intervals. The five regions add up to the North. ", south_is),
  "",
  "slide_excess_by_cause_and_region_2023-25",
  paste0("Excess of each northern region over the South at ages 25", dash, "49 in 2023", dash, "25, women and men: each band is the gap between the region", apos, "s and the South", apos,
         "s death rates from one group of causes, directly age-standardised to the 2013 European Standard Population within the age band, as a percentage of the South", apos,
         "s rate from all causes (script 18). The bands add up to the gap from all causes, marked by a cross. Other causes are diabetes, dementia, digestive disease, other",
         " mental, behavioural and neurological conditions, genitourinary disease, ill-defined causes, other external causes, COVID-19 and all other causes. ", south_is),
  "",
  "slide_death_rates_by_region_ages_25-49",
  paste0("Death rates at ages 25", dash, "49 in the nine regions of England, all causes, persons, directly age-standardised to the 2013 European Standard Population within the age",
         " band (script 18), for three-year moving periods drawn at their middle year. The North East and London are drawn more heavily. The grey strip marks 2020", dash, "22."),
  "",
  "slide_excess_by_registration_and_occurrence_ages_25-49",
  paste0("Northern excess in the death rate at ages 25", dash, "49, all causes, persons, with deaths counted by year of registration and by year of occurrence: 100 x (rate ratio ", minus,
         " 1), with the rate ratio from Poisson models of deaths on area, five-year age group and sex (script 17), for three-year moving periods drawn at their middle year.",
         " Bands are 95% confidence intervals. Deaths registered after 2025 are in neither table, so by occurrence the line stops at 2020", dash, "22; the open circle is 2021", dash,
         "23, in which deaths of 2023 had two years to be registered. The grey strip marks 2020", dash, "22. The South includes London."),
  "",
  "slide_registration_backlog_ages_25-49",
  paste0("Deaths at ages 25", dash, "49 that had occurred but were not yet registered at the end of each year, 1981", dash, "2022, persons, in days of deaths: 365.25 times their number,",
         " divided by the deaths registered in the year (script 17). If deaths and delays were steady this would be the mean time from death to registration. Later years are not",
         " drawn, because deaths still unregistered at the end of 2025 are missing from them. The grey strip marks 2020", dash, "22."),
  "",
  "slide_death_rates_by_region_maps_ages_25-49",
  paste0("Death rates at ages 25", dash, "49 in the nine regions of England in 1981", dash, "90 and 2023", dash, "25, all causes, persons, per 100,000 a year, directly age-standardised to",
         " the 2013 European Standard Population within the age band (script 18). The two maps share one scale of five classes, and the number on each region is its rate",
         " rounded to a whole number. Outlines of the regions: ONS Open Geography Portal, Regions (December 2025), generalised to 500 m and clipped to the coastline. Source:",
         " Office for National Statistics licensed under the Open Government Licence v.3.0. Contains OS data ", copyright, " Crown copyright and database right 2026."),
  "", src)
writeLines(enc2utf8(notes), file.path(outdir, "slide_chart_notes_regions_and_occurrence.txt"), useBytes = TRUE)
cat("Files written to", normalizePath(outdir), "\n"); print(list.files(outdir, pattern = "region|registration"))
