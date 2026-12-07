## ============================================================================
## Summary statistics: booktabs tables, figures and a compilable document
##
## Output in SummaryStats/:
##   tab_covariates.tex          respondent characteristics (the regressors)
##   tab_hours_distribution.tex  distribution of weekly hours by category
##   tab_hours_by_group.tex      mean weekly hours by sex x children
##   tab_hours_by_status.tex     mean weekly hours by own labor-force status
##   fig_hours_distribution.pdf  histograms of positive weekly hours
##   fig_hours_by_age.pdf        mean weekly hours by age and sex
##   fig_hours_by_status.pdf     mean weekly hours by labor-force status and sex
##   fig_hours_by_year.pdf       mean weekly hours by survey year and sex
##   summary_stats.tex           document with all of the above (PDF compiled to Output/)
##
## All statistics use the ATUS final weights (`weight`); N is unweighted.
## Hours are weekly (daily diary minutes x 7 / 60).
## ============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, tidyr, ggplot2)

## sf3(), tex_escape(), tex_number(), stack_header(), tex_table(), compile_pdf()
source("util/tex_helpers.R")

out_dir <- "SummaryStats/"
dir.create(out_dir, showWarnings = FALSE)

load("Data/atus.rda")

categories <- c("Inside Housework", "Maintenance", "Errands", "Childcare", "Adultcare")
status_lab <- c("full-time" = "Employed full-time", "part-time" = "Employed part-time",
                "unemployed" = "Unemployed", "retired" = "Retired", "disabled" = "Disabled",
                "in school" = "In school", "homemaker" = "Homemaker", "other NILF" = "Other not in labor force")
spouse_lab <- c("full-time" = "Spouse employed full-time", "part-time" = "Spouse employed part-time",
                "not employed" = "Spouse not employed", "no spouse" = "No spouse or partner")
sex_cols   <- c(Men = "#257de0", Women = "#f47230")   # categorical slots 1-2

## ---- weighted statistics -----------------------------------------------------
wmean <- function(x, w) { ok <- !is.na(x); sum(x[ok] * w[ok]) / sum(w[ok]) }
wsd   <- function(x, w) { ok <- !is.na(x); m <- wmean(x, w); sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok])) }
wquantile <- function(x, w, p) {
  ok <- !is.na(x); o <- order(x[ok]); x <- x[ok][o]; cw <- cumsum(w[ok][o]) / sum(w[ok])
  sapply(p, function(q) x[which(cw >= q)[1]])
}

## ---- data: one row per respondent, hours by category in columns ---------------
resp <- atus |>
  select(hhid, category, hours) |>
  pivot_wider(names_from = category, values_from = hours) |>
  left_join(atus |> distinct(hhid, .keep_all = TRUE) |> select(-category, -hours), by = "hhid") |>
  mutate(
    Total      = rowSums(across(all_of(categories))),
    `Work and Studies` = work_and_studies_hours,
    sex_lab    = ifelse(sex == "male", "Men", "Women"),
    kids       = ifelse(n_child > 0, "With children", "No children"),
    partnered  = as.numeric(spouse_status != "no spouse"),
    male       = as.numeric(sex == "male")
  )
hour_vars <- c(categories, "Total", "Work and Studies")

## long format for the figures; Childcare only for respondents with children
long <- resp |>
  select(hhid, weight, sex_lab, kids, age, year, status, all_of(hour_vars)) |>
  pivot_longer(all_of(hour_vars), names_to = "category", values_to = "hours") |>
  filter(!(category == "Childcare" & kids == "No children")) |>
  mutate(category = factor(category, levels = hour_vars))

## =============================================================================
## Tables
## =============================================================================

## ---- T1: respondent characteristics -------------------------------------------
cov_rows <- list(
  ## label, variable / expression, continuous?, subset
  list("Age",                               ~ age,                    TRUE),
  list("Male",                              ~ male,                   FALSE),
  list("Spouse or partner present",         ~ partnered,              FALSE),
  list("Number of children",                ~ n_child,                TRUE),
  list("Age of youngest child$^{a}$",       ~ ifelse(n_child > 0, youngest, NA), TRUE),
  list("Other household members",           ~ n_other,                TRUE),
  list("Homeowner",                         ~ homeowner,              FALSE),
  list("Pet care on diary day",             ~ has_pet,                FALSE),
  list("Work and studies (weekly hours)",   ~ work_and_studies_hours, TRUE)
)
cov_rows <- c(
  cov_rows,
  lapply(names(status_lab), function(s) list(status_lab[[s]], as.formula(paste0("~ as.numeric(status == '", s, "')")), FALSE)),
  lapply(names(spouse_lab), function(s) list(spouse_lab[[s]], as.formula(paste0("~ as.numeric(spouse_status == '", s, "')")), FALSE))
)
samples <- list("All" = resp, "No children" = filter(resp, n_child == 0), "With children" = filter(resp, n_child > 0))

cell <- function(d, f, continuous) {
  x <- eval(f[[2]], d)
  if (all(is.na(x))) return("--")
  m <- tex_number(sf3(wmean(x, d$weight)))
  if (continuous) paste0(m, " (", sf3(wsd(x, d$weight)), ")") else m
}
body <- t(sapply(cov_rows, function(r) c(r[[1]], sapply(samples, cell, f = r[[2]], continuous = r[[3]]))))
body <- rbind(body, c("Respondents (N)", sapply(samples, function(d) prettyNum(nrow(d), big.mark = ","))))
n_basic <- 9; n_status <- length(status_lab); n_spouse <- length(spouse_lab)

writeLines(tex_table(
  body, header = c("", names(samples)),
  caption = "Respondent characteristics, ATUS 2003--2024",
  label   = "tab:covariates",
  align   = "lccc",
  midrule_before = c(n_basic + 1, n_basic + n_status + 1, n_basic + n_status + n_spouse + 1),
  notes   = paste("Weighted means; standard deviations in parentheses for continuous variables, the rest are shares.",
                  "Own labor-force status: ATUS for employed / unemployed / not in labor force and full- vs. part-time,",
                  "CPS for the reason of not being in the labor force. $^{a}$ Respondents with children only.")
), paste0(out_dir, "tab_covariates.tex"))

## ---- T2: distribution of weekly hours ----------------------------------------
dist_stats <- long |>
  group_by(category) |>
  summarize(
    Mean = wmean(hours, weight), SD = wsd(hours, weight),
    `Share $>$ 0` = wmean(hours > 0, weight),
    P25 = wquantile(hours, weight, .25), Median = wquantile(hours, weight, .5),
    P75 = wquantile(hours, weight, .75), P95 = wquantile(hours, weight, .95),
    Max = max(hours), N = n(), .groups = "drop")
body <- cbind(tex_escape(as.character(dist_stats$category)),
              apply(as.matrix(dist_stats[, 2:9]), 2, function(x) tex_number(sf3(x))),
              prettyNum(dist_stats$N, big.mark = ","))
writeLines(tex_table(
  body, header = c("", names(dist_stats)[-1]),
  caption = "Distribution of weekly hours by time-use category",
  label   = "tab:hours-distribution",
  align   = paste0("l", strrep("c", 9)),
  midrule_before = which(dist_stats$category == "Total"),
  size    = "\\footnotesize",
  notes   = paste("Weighted statistics of weekly hours. Childcare: respondents with children under 18 in the household only.",
                  "Total is the sum of the five household-production categories; Work and Studies is the regressor.")
), paste0(out_dir, "tab_hours_distribution.tex"))

## ---- T3: mean weekly hours by sex x children ----------------------------------
grp <- long |>
  group_by(category, kids, sex_lab) |>
  summarize(m = wmean(hours, weight), .groups = "drop") |>
  mutate(col = paste(sex_lab, tolower(kids), sep = ", ")) |>
  select(-kids, -sex_lab) |>
  pivot_wider(names_from = col, values_from = m)
cols <- c("Men, no children", "Women, no children", "Men, with children", "Women, with children")
body <- cbind(tex_escape(as.character(grp$category)),
              apply(as.matrix(grp[, cols]), 2, function(x) tex_number(sf3(x))))
body[is.na(body)] <- "--"
body[body == ""]  <- "--"
writeLines(tex_table(
  body, header = c("", paste0("\\begin{tabular}[b]{@{}c@{}}", sub(", ", ", \\\\\\\\ ", cols), "\\end{tabular}")),
  caption = "Mean weekly hours by sex and presence of children",
  label   = "tab:hours-by-group",
  align   = "lcccc",
  midrule_before = which(grp$category == "Total"),
  notes   = "Weighted means. Children: any household member under 18."
), paste0(out_dir, "tab_hours_by_group.tex"))

## ---- T4: mean weekly hours by own labor-force status --------------------------
st <- resp |>
  group_by(status) |>
  summarize(Childcare_kids = wmean(ifelse(n_child > 0, Childcare, NA), weight),   # before across() overwrites Childcare
            across(all_of(hour_vars), ~ wmean(.x, weight)),
            N = n(), .groups = "drop") |>
  mutate(Childcare = Childcare_kids)
body <- cbind(unname(status_lab[as.character(st$status)]),
              apply(as.matrix(st[, hour_vars]), 2, function(x) tex_number(sf3(x))),
              prettyNum(st$N, big.mark = ","))
writeLines(tex_table(
  body, header = c("", stack_header(tex_escape(hour_vars)), "N"),
  caption = "Mean weekly hours by own labor-force status",
  label   = "tab:hours-by-status",
  align   = paste0("l", strrep("c", length(hour_vars) + 1)),
  size    = "\\footnotesize", tabcolsep = "3pt",
  notes   = "Weighted means. Childcare: respondents with children under 18 in the household only."
), paste0(out_dir, "tab_hours_by_status.tex"))

## =============================================================================
## Figures (vector PDF)
## =============================================================================

theme_ss <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey90", linewidth = .3),
        strip.text = element_text(face = "bold", hjust = 0),
        legend.position = "top", legend.title = element_blank())

## ---- F1: distribution of positive hours ---------------------------------------
pos <- long |> filter(hours > 0, category %in% c(categories, "Total"))
marks <- pos |>
  group_by(category) |>
  summarize(Mean = wmean(hours, weight), Median = wquantile(hours, weight, .5),
            p98 = wquantile(hours, weight, .98), .groups = "drop") |>
  left_join(select(dist_stats, category, share = `Share $>$ 0`), by = "category") |>
  mutate(strip = paste0(category, " (", round(100 * share), "% > 0)"),
         strip = factor(strip, levels = strip[order(category)]))
pos <- pos |> left_join(select(marks, category, strip, p98), by = "category") |> filter(hours <= p98)
marks_long <- marks |> pivot_longer(c(Mean, Median), names_to = "stat", values_to = "x")

p1 <- ggplot(pos, aes(hours, weight = weight)) +
  ## 1.75 weekly hours = 15 diary minutes per day, the unit respondents report in
  geom_histogram(aes(y = after_stat(density)), binwidth = 1.75, boundary = 0,
                 fill = "grey75", colour = "white", linewidth = .2) +
  geom_vline(data = marks_long, aes(xintercept = x, linetype = stat), colour = "grey20", linewidth = .5) +
  scale_linetype_manual(values = c(Mean = "dashed", Median = "solid")) +
  facet_wrap(~ strip, scales = "free", ncol = 3) +
  labs(x = "Weekly hours (respondents with hours > 0, up to the 98th percentile)", y = "Density") +
  theme_ss
ggsave(paste0(out_dir, "fig_hours_distribution.pdf"), p1, width = 7.5, height = 5)

## ---- F2: hours by age and sex --------------------------------------------------
by_age <- long |>
  filter(category %in% c(categories, "Total"), age <= 80) |>
  group_by(category, sex_lab, age) |>
  summarize(m = wmean(hours, weight), .groups = "drop") |>
  arrange(category, sex_lab, age) |>
  group_by(category, sex_lab) |>
  mutate(smooth = as.numeric(stats::filter(m, rep(1 / 5, 5), sides = 2))) |>   # 5-year moving average
  ungroup()
p2 <- ggplot(by_age, aes(age, colour = sex_lab)) +
  geom_line(aes(y = m), alpha = .35, linewidth = .4) +
  geom_line(aes(y = smooth), linewidth = .8, na.rm = TRUE) +
  scale_colour_manual(values = sex_cols) +
  facet_wrap(~ category, scales = "free_y", ncol = 3) +
  labs(x = "Age", y = "Mean weekly hours") +
  theme_ss
ggsave(paste0(out_dir, "fig_hours_by_age.pdf"), p2, width = 7.5, height = 5)

## ---- F3: hours by labor-force status and sex -----------------------------------
by_status <- long |>
  filter(category %in% c(categories, "Total")) |>
  group_by(category, sex_lab, status) |>
  summarize(m = wmean(hours, weight), .groups = "drop") |>
  mutate(status = factor(status_lab[as.character(status)], levels = rev(status_lab)))
p3 <- ggplot(by_status, aes(m, status, fill = sex_lab)) +
  geom_col(position = position_dodge(width = .8), width = .75) +
  scale_fill_manual(values = sex_cols) +
  facet_wrap(~ category, scales = "free_x", ncol = 3) +
  labs(x = "Mean weekly hours", y = NULL) +
  theme_ss + theme(panel.grid.major.y = element_blank())
ggsave(paste0(out_dir, "fig_hours_by_status.pdf"), p3, width = 7.5, height = 6)

## ---- F4: hours by survey year and sex ------------------------------------------
by_year <- long |>
  filter(category %in% c(categories, "Total")) |>
  group_by(category, sex_lab, year) |>
  summarize(m = wmean(hours, weight), .groups = "drop")
p4 <- ggplot(by_year, aes(year, m, colour = sex_lab)) +
  geom_line(linewidth = .6) +
  geom_point(size = 1) +
  scale_colour_manual(values = sex_cols) +
  facet_wrap(~ category, scales = "free_y", ncol = 3) +
  labs(x = "Survey year", y = "Mean weekly hours") +
  theme_ss
ggsave(paste0(out_dir, "fig_hours_by_year.pdf"), p4, width = 7.5, height = 5)

## =============================================================================
## Document
## =============================================================================

fig <- function(file, caption, label) c(
  "\\begin{figure}[htbp]", "\\centering",
  paste0("\\includegraphics[width=\\textwidth]{", file, "}"),
  paste0("\\caption{", caption, "}"), paste0("\\label{", label, "}"),
  "\\end{figure}", "")

writeLines(c(
  "\\documentclass[11pt]{article}",
  "\\usepackage[margin=1in]{geometry}",
  "\\usepackage{booktabs}",
  "\\usepackage{graphicx}",
  "\\begin{document}",
  "\\input{tab_covariates}",
  "\\input{tab_hours_distribution}",
  "\\input{tab_hours_by_group}",
  "\\input{tab_hours_by_status}",
  "\\clearpage",
  fig("fig_hours_distribution.pdf",
      "Distribution of weekly hours among respondents with positive hours (weighted), in bins of 1.75 hours (15 diary minutes a day), up to the 98th percentile. Panel titles give the share with hours $>$ 0; Childcare: respondents with children only.",
      "fig:hours-distribution"),
  fig("fig_hours_by_age.pdf",
      "Mean weekly hours by age and sex (weighted). Thin lines: single years of age; thick lines: 5-year moving average.",
      "fig:hours-by-age"),
  fig("fig_hours_by_status.pdf",
      "Mean weekly hours by own labor-force status and sex (weighted).",
      "fig:hours-by-status"),
  fig("fig_hours_by_year.pdf",
      "Mean weekly hours by survey year and sex (weighted).",
      "fig:hours-by-year"),
  "\\end{document}"
), paste0(out_dir, "summary_stats.tex"))

compile_pdf(out_dir, "summary_stats.tex")
