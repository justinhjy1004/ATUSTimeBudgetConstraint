## ============================================================================
## DVD vs. regression comparison: LaTeX report (tables, figures, PDF)
##
## Reads the CSVs written by 04b_dvd_estimates_comparison.R
## (Regression/dvd_comparison/) and writes the report next to them, in the same folder:
##   tab_category_mapping.tex   our categories vs. DVD subgroups
##   tab_cell_definitions.tex   ATUS/CPS rules that reproduce the DVD cells
##   tab_error_summary.tex      bias / MAE / RMSE / correlation by estimate
##   tab_bias_by_status.tex     mean error of y_reg by employment status
##   tab_examples.tex           selected DVD tables, all estimates
##   fig_reg_vs_dvd.pdf         y_reg vs. y_dvd, one point per DVD table
##   fig_all_estimates.pdf      raw mean, y_reg and y_plugin vs. y_dvd
##   fig_error_by_status.pdf    distribution of y_reg - y_dvd by status
##   dvd_comparison.tex         report: what was done + all of the above (PDF compiled to Output/)
## ============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, tidyr, readr, ggplot2)

## sf3(), tex_escape(), tex_number(), stack_header(), tex_table(), compile_pdf()
source("util/tex_helpers.R")

in_dir  <- "Regression/dvd_comparison/"
out_dir <- in_dir
dir.create(out_dir, showWarnings = FALSE)

cmp <- read_csv(paste0(in_dir, "dvd_comparison.csv"), show_col_types = FALSE)

cats       <- c("Inside Housework", "Maintenance", "Errands", "Childcare", "Adultcare", "Total")
statuses   <- c("Employed full-time", "Employed part-time", "Unemployed", "Retired",
                "Disabled and unable to work", "Homemaker not in labor force", "In school full-time")
example_id <- c(1, 118, 213, 300, 366, 378)   # DVD tables shown in tab_examples
cmp <- mutate(cmp, category = factor(category, levels = cats))

n_tables <- n_distinct(cmp$table_id)
num <- function(x) tex_number(sf3(x))       # 3 s.f. with LaTeX minus sign

## ---- numbers quoted in the text ----------------------------------------------
tot      <- filter(cmp, category == "Total")
n_within <- sum(abs(tot$n_ours / tot$n_respondents - 1) <= .01)
max_ndev <- max(abs(tot$n_ours / tot$n_respondents - 1))
rawdvd   <- cmp |> group_by(category) |> summarize(mad = mean(abs(y_raw_dvd - y_dvd)))
stat_of  <- function(est, ctg, f) { x <- filter(cmp, category == ctg); f(x[[paste0("err_", est)]], x) }
bias     <- function(est, ctg) stat_of(est, ctg, function(e, x) mean(e))
mae      <- function(est, ctg) stat_of(est, ctg, function(e, x) mean(abs(e)))

## =============================================================================
## Tables
## =============================================================================

## ---- T1: category mapping (definitions, static) -------------------------------
mapping <- rbind(
  c("Inside Housework", "Inside Housework (386); Food Cooking \\& Clean-up (387)"),
  c("Maintenance",      "Pets, Home \\& Vehicles (388)"),
  c("Errands",          "Household Management (389); Shopping (390); Obtaining Services (391); Travel for Household Activity (392)"),
  c("Childcare",        "Household Children (393)"),
  c("Adultcare",        "Household Adults (394)"),
  c("Total",            "Sum of the above"),
  c("Not compared",     "Travel for Household Members (396); Non-Household Members (395, 397)")
)
writeLines(tex_table(
  mapping, header = c("Our category", "DVD subgroups (DVD table)"),
  caption = "Mapping of our time-use categories to the DVD subgroups",
  label = "tab:category-mapping", align = "lp{0.68\\textwidth}",
  midrule_before = 7
), paste0(out_dir, "tab_category_mapping.tex"))

## ---- T2: cell definitions (static) --------------------------------------------
defs <- rbind(
  c("Married",                      "Spouse \\emph{or unmarried partner} present (ATUS \\texttt{TRSPPRES} 1--2)"),
  c("Spouse employed / not",        "ATUS \\texttt{TESPEMPNOT}"),
  c("Employed full-time",           "CPS \\texttt{PEMLR} 1--2 and \\texttt{PRFTLF} = 1"),
  c("Employed part-time",           "CPS \\texttt{PEMLR} 1--2, otherwise"),
  c("Unemployed",                   "CPS \\texttt{PEMLR} 3--4"),
  c("Retired",                      "CPS \\texttt{PEMLR} = 5"),
  c("Disabled and unable to work",  "CPS \\texttt{PEMLR} = 6 or \\texttt{PENLFACT} 1--2 (disabled, ill)"),
  c("In school full-time",          "CPS \\texttt{PENLFACT} = 3"),
  c("Homemaker",                    "CPS \\texttt{PENLFACT} = 4"),
  c("Age bands",                    "CPS age \\texttt{PRTAGE}"),
  c("Children / youngest child",    "ATUS \\texttt{TRCHILDNUM}, \\texttt{TRYHHCHILD}"),
  c("Living alone / with spouse only", "CPS household size \\texttt{HRNUMHOU} = 1 / 2"),
  c("Years, weights",               "2003--2023; \\texttt{TUFNWGTP} (\\texttt{TU20FWGT} in 2020)")
)
writeLines(tex_table(
  defs, header = c("DVD cell dimension", "Rule"),
  caption = "Assignment of ATUS respondents to the DVD demographic cells",
  label = "tab:cell-definitions", align = "lp{0.6\\textwidth}",
  notes = paste0("These rules reproduce the DVD respondent counts within 1\\% for ", n_within, " of ",
                 n_tables, " tables (largest deviation ", sf3(100 * max_ndev), "\\%). They only decide ",
                 "who belongs to a cell; the model is evaluated at each respondent's own covariates.")
), paste0(out_dir, "tab_cell_definitions.tex"))

## ---- T3: error summary ----------------------------------------------------------
summ <- cmp |>
  group_by(category) |>
  summarize(
    raw_bias = mean(err_raw), raw_mae = mean(abs(err_raw)),
    reg_bias = mean(err_reg), reg_mae = mean(abs(err_reg)), reg_rmse = sqrt(mean(err_reg^2)),
    reg_cor  = cor(y_reg, y_dvd),
    plug_bias = mean(err_plugin, na.rm = TRUE), plug_mae = mean(abs(err_plugin), na.rm = TRUE),
    mean_dvd = mean(y_dvd), n = n(), .groups = "drop")
body <- cbind(as.character(summ$category), num(summ$mean_dvd),
              apply(as.matrix(select(summ, raw_bias:plug_mae)), 2, num), summ$n)
writeLines(tex_table(
  body, header = c("", "Mean", "Bias", "MAE", "Bias", "MAE", "RMSE", "Corr.", "Bias", "MAE", "N"),
  header_above = c(
    "& DVD & \\multicolumn{2}{c}{Raw mean} & \\multicolumn{4}{c}{$\\hat y^{\\mathrm{reg}}$} & \\multicolumn{2}{c}{$\\hat y^{\\mathrm{plug}}$} & \\\\",
    "\\cmidrule(lr){3-4} \\cmidrule(lr){5-8} \\cmidrule(lr){9-10}"),
  caption = "Error of each estimate relative to the DVD, across DVD tables (weekly hours)",
  label = "tab:error-summary", align = "lcccccccccc",
  midrule_before = which(summ$category == "Total"),
  size = "\\footnotesize", tabcolsep = "4pt",
  notes = paste("Bias: mean of estimate $-$ DVD; MAE: mean absolute error; Corr.: correlation with the DVD across tables;",
                "N: number of DVD tables (Childcare only for cells with children).")
), paste0(out_dir, "tab_error_summary.tex"))

## ---- T4: bias of y_reg by employment status -------------------------------------
bs <- cmp |>
  mutate(emp_status = ifelse(is.na(emp_status), "All (age and sex only)", emp_status)) |>
  group_by(emp_status, category) |>
  summarize(b = mean(err_reg), n = n_distinct(table_id), .groups = "drop")
n_by_status <- bs |> group_by(emp_status) |> summarize(n = max(n))
bw <- bs |> select(-n) |>
  pivot_wider(names_from = category, values_from = b) |>
  left_join(n_by_status, by = "emp_status") |>
  mutate(emp_status = factor(emp_status, levels = c(statuses, "All (age and sex only)"))) |>
  arrange(emp_status)
body <- cbind(as.character(bw$emp_status), apply(as.matrix(bw[, cats]), 2, num), bw$n)
writeLines(tex_table(
  body, header = c("", stack_header(cats), "Tables"),
  caption = "Mean error of $\\hat y^{\\mathrm{reg}}$ relative to the DVD by employment status of the DVD cell (weekly hours)",
  label = "tab:bias-by-status", align = paste0("l", strrep("c", length(cats) + 1)),
  midrule_before = nrow(bw),
  size = "\\footnotesize", tabcolsep = "4pt",
  notes = "Mean of $\\hat y^{\\mathrm{reg}} - y^{\\mathrm{DVD}}$ over the DVD tables of each status. Tables 366--385 cover age and sex only."
), paste0(out_dir, "tab_bias_by_status.tex"))

## ---- T5: selected DVD tables ----------------------------------------------------
ex <- cmp |>
  filter(table_id %in% example_id) |>
  arrange(match(table_id, example_id), category)
first <- !duplicated(ex$table_id)
## compact table titles so they fit on one line
short_title <- function(x) {
  for (r in list(c(", Regardless of spousal employment", ""), c("Employed ", ""), c("Youngest child ages", "youngest child"),
                 c("No minor children in home", "no minor children"), c("Homemaker not in labor force", "homemaker"),
                 c("All ages", "all ages"), c("Disabled and unable to work", "disabled")))
    x <- gsub(r[1], r[2], x, fixed = TRUE)
  x
}
body <- cbind(ifelse(first, paste0("\\multicolumn{5}{l}{\\emph{Table ", ex$table_id, ": ", tex_escape(short_title(ex$title)), "}} \\\\ "), ""),
              as.character(ex$category), num(ex$y_dvd), num(ex$y_raw), num(ex$y_reg), num(ex$y_plugin))
## the table title goes on its own row above the first category of each table
body <- cbind(paste0(body[, 1], body[, 2]), body[, 3:6])
writeLines(tex_table(
  body, header = c("", "$y^{\\mathrm{DVD}}$", "Raw mean", "$\\hat y^{\\mathrm{reg}}$", "$\\hat y^{\\mathrm{plug}}$"),
  caption = "Selected DVD tables: DVD weekly hours and our estimates",
  label = "tab:examples", align = "lcccc",
  midrule_before = which(first)[-1],
  size = "\\footnotesize"
), paste0(out_dir, "tab_examples.tex"))

## =============================================================================
## Figures (vector PDF)
## =============================================================================

theme_r <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey90", linewidth = .3),
        strip.text = element_text(face = "bold", hjust = 0))

long <- cmp |>
  select(table_id, category, y_dvd, `Raw mean` = y_raw, `y_reg (mean prediction)` = y_reg,
         `y_plug (at DVD means)` = y_plugin) |>
  pivot_longer(-c(table_id, category, y_dvd), names_to = "estimate", values_to = "y") |>
  mutate(estimate = factor(estimate, levels = c("Raw mean", "y_reg (mean prediction)", "y_plug (at DVD means)")))

p1 <- ggplot(filter(long, estimate == "y_reg (mean prediction)"), aes(y_dvd, y)) +
  geom_abline(linetype = "dashed", colour = "grey50", linewidth = .4) +
  geom_point(colour = "#257de0", alpha = .6, size = 1.2) +
  facet_wrap(~ category, scales = "free", ncol = 3) +
  labs(x = "DVD weekly hours", y = "Model: mean predicted weekly hours") +
  theme_r
ggsave(paste0(out_dir, "fig_reg_vs_dvd.pdf"), p1, width = 7.5, height = 5)

p2 <- ggplot(long, aes(y_dvd, y)) +
  geom_abline(linetype = "dashed", colour = "grey50", linewidth = .4) +
  geom_point(colour = "#257de0", alpha = .5, size = .8, na.rm = TRUE) +
  facet_grid(estimate ~ category, scales = "free") +
  scale_x_continuous(n.breaks = 3) +
  labs(x = "DVD weekly hours", y = "Our estimate (weekly hours)") +
  theme_r + theme(strip.text.y = element_text(angle = 0, hjust = 0, size = 7),
                  strip.text.x = element_text(size = 7))
ggsave(paste0(out_dir, "fig_all_estimates.pdf"), p2, width = 7.5, height = 5.5)

p3 <- cmp |>
  filter(!is.na(emp_status)) |>
  mutate(emp_status = factor(emp_status, levels = rev(statuses))) |>
  ggplot(aes(err_reg, emp_status)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50", linewidth = .4) +
  geom_boxplot(outlier.size = .6, linewidth = .3, fill = "grey90") +
  facet_wrap(~ category, scales = "free_x", ncol = 3) +
  labs(x = "Model minus DVD (weekly hours)", y = NULL) +
  theme_r + theme(panel.grid.major.y = element_blank())
ggsave(paste0(out_dir, "fig_error_by_status.pdf"), p3, width = 7.5, height = 5.5)

## =============================================================================
## Report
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
  "\\title{Regression estimates vs.\\ \\emph{The Dollar Value of a Day} (2023)}",
  "\\author{}",
  "\\date{\\today}",
  "\\begin{document}",
  "\\maketitle",
  "",
  "\\section{Purpose}",
  paste0("\\emph{The Dollar Value of a Day} (DVD, 2023 edition) reports average weekly hours by time-use ",
         "category for ", n_tables, " demographic cells (e.g.\\ married women, employed full-time, youngest child aged 6--12), ",
         "pooling the ATUS 2003--2023. We ask whether our quasi-Poisson regressions (one per time-use category and ",
         "sex $\\times$ presence-of-children subsample, \\texttt{01a\\_estimation\\_ATUS.R}) reproduce these averages."),
  "",
  "\\section{What was done}",
  "\\paragraph{1. DVD extraction (\\texttt{04a}).}",
  paste0("All ", n_tables, " demographic tables (Tables 1--385) were extracted from the PDF: weekly hours, 95\\% confidence ",
         "intervals and the cell averages the DVD reports (age, household size, child count, homeowner share, hours of work, ",
         "education and commuting). The ATUS activity codes behind each DVD category (Tables 386--412) were extracted too. ",
         "Within every table the subgroups add up to the major categories and to 168 hours."),
  "\\paragraph{2. Categories.}",
  paste0("The DVD subgroups were summed into our five categories (Table~\\ref{tab:category-mapping}). With care travel excluded, ",
         "our activity codes for these categories are the DVD's."),
  "\\paragraph{3. Cells.}",
  paste0("The DVD does not publish how it assigns respondents to cells. We chose rules (Table~\\ref{tab:cell-definitions}) ",
         "that reproduce its respondent counts: within 1\\% for ", n_within, " of ", n_tables, " tables. Two choices were decisive: ",
         "\\emph{married} includes unmarried partners, and own labor-force status and age come from the CPS interview, ",
         "2--5 months before the diary day. With these cells, our raw weighted means computed with the DVD's activity codes ",
         "match the DVD to within ", sf3(max(rawdvd$mad)), " weekly hours on average in every category."),
  "\\paragraph{4. Estimates.} For every DVD table and category we compute",
  "\\begin{itemize}",
  "\\item $y^{\\mathrm{DVD}}$: the DVD weekly hours;",
  "\\item \\emph{raw mean}: our weighted mean for the respondents in the cell, with our activity codes;",
  paste0("\\item $\\hat y^{\\mathrm{reg}}$ (main): the weighted mean, over the respondents in the cell, of each respondent's ",
         "model prediction at their own covariates;"),
  paste0("\\item $\\hat y^{\\mathrm{plug}}$: the model prediction at the cell averages reported by the DVD (age, work hours, ",
         "homeowner share, child count), with the remaining covariates (pet care, spouse and own status mix, youngest child) ",
         "taken from the microdata cell."),
  "\\end{itemize}",
  paste0("$\\hat y^{\\mathrm{reg}}$ is the preferred estimate: with a log link the prediction at the average covariates ",
         "is not the average prediction, and the DVD does not report all covariates. The gap between the raw mean and ",
         "$y^{\\mathrm{DVD}}$ measures differences in data and definitions; the gap between $\\hat y^{\\mathrm{reg}}$ and the ",
         "raw mean measures the fit of the model."),
  "",
  "\\section{Results}",
  paste0("Table~\\ref{tab:error-summary} summarises the errors across DVD tables. On average $\\hat y^{\\mathrm{reg}}$ is off by ",
         num(bias("reg", "Total")), " weekly hours for total household production (mean absolute error ",
         sf3(mae("reg", "Total")), "), against a DVD mean of ", sf3(mean(filter(cmp, category == "Total")$y_dvd)),
         " hours. The plug-in estimate is biased by ", num(bias("plugin", "Total")), " hours, consistent with the ",
         "log-link argument above. Table~\\ref{tab:bias-by-status} and Figure~\\ref{fig:error-by-status} break the ",
         "error down by the employment status of the cell; Table~\\ref{tab:examples} shows a few individual DVD tables."),
  "",
  "\\input{tab_category_mapping}",
  "\\input{tab_cell_definitions}",
  "\\input{tab_error_summary}",
  "\\input{tab_bias_by_status}",
  "\\input{tab_examples}",
  "\\clearpage",
  fig("fig_reg_vs_dvd.pdf",
      "Mean model prediction $\\hat y^{\\mathrm{reg}}$ against the DVD weekly hours, one point per DVD table. Dashed: 45-degree line.",
      "fig:reg-vs-dvd"),
  fig("fig_all_estimates.pdf",
      "Raw mean, $\\hat y^{\\mathrm{reg}}$ and $\\hat y^{\\mathrm{plug}}$ against the DVD weekly hours. Dashed: 45-degree line.",
      "fig:all-estimates"),
  fig("fig_error_by_status.pdf",
      "Distribution across DVD tables of $\\hat y^{\\mathrm{reg}} - y^{\\mathrm{DVD}}$ by employment status of the cell.",
      "fig:error-by-status"),
  "\\end{document}"
), paste0(out_dir, "dvd_comparison.tex"))

compile_pdf(out_dir, "dvd_comparison.tex")
