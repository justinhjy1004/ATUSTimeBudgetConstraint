## ============================================================================
## LaTeX (booktabs) regression tables, 3 significant figures, and their PDF
##
## Reads the models saved by 01a_estimation_ATUS.R (Regression/qp_regressions.rds),
## so the tables can be rebuilt without re-estimating.
##
## Output in RegressionTables/:
##   <demographic>_A_regression.tex, _B_variance.tex, _C_correlation.tex
##     table environments, ready for \input{} (needs \usepackage{booktabs})
##   regression_tables.tex   a document that \input{}s all of them
##   regression_tables.pdf   compiled with pdflatex (if installed), written to Output/
## ============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(modelsummary)

## shared LaTeX helpers: sf3(), tex_escape(), tex_number(), tex_table(), compile_pdf(), ...
source("util/tex_helpers.R")

reg_table_path <- "RegressionTables/"

## caption-friendly demographic: "female - with children" -> "Female, with children"
pretty_demo <- function(x) { x <- sub(" - ", ", ", x); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }

coef_labels <- c(
  "(Intercept)"               = "Intercept",
  "age"                       = "Age",
  "I(age^2)"                  = "Age$^2$",
  "work_and_studies_hours"    = "Work and studies hours",
  "has_pet"                   = "Pet care",
  "homeowner"                 = "Homeowner",
  "spouse_statusno spouse"    = "Spouse: none",
  "spouse_statusnot employed" = "Spouse: not employed",
  "spouse_statuspart-time"    = "Spouse: part-time",
  "statuspart-time"           = "Status: part-time",
  "statusunemployed"          = "Status: unemployed",
  "statusretired"             = "Status: retired",
  "statusdisabled"            = "Status: disabled",
  "statusin school"           = "Status: in school",
  "statushomemaker"           = "Status: homemaker",
  "statusother NILF"          = "Status: other NILF",
  "n_child"                   = "Number of children",
  "youngest"                  = "Age of youngest child"
)
label_terms <- function(x) ifelse(x %in% names(coef_labels), coef_labels[x], tex_escape(x))

## ---- A: regression coefficients -------------------------------------------
write_regression_tex <- function(fitK, demographic) {
  df <- modelsummary(
    fitK,
    output    = "data.frame",
    fmt       = sf3,
    conf_level = NULL,                     # no confidence intervals (not shown, slow)
    ci_method  = "wald",
    estimate  = "{estimate}{stars}",
    statistic = "({std.error})",
    stars     = c("+" = .1, "*" = .05, "**" = .01, "***" = .001),
    gof_map   = data.frame(raw = "nobs", clean = "Observations", fmt = 0)
  )
  models <- names(fitK)
  body <- as.matrix(df[, models, drop = FALSE])
  body[] <- tex_number(body)
  ## term label only on the estimate row, not on the standard-error row
  term <- ifelse(df$statistic == "estimate" | df$part == "gof", label_terms(df$term), "")
  body <- cbind(term, body)

  tex_table(
    body, header = c("", stack_header(tex_escape(models))),
    caption = paste0("Quasi-Poisson regression estimates (log link), weekly hours: ", pretty_demo(demographic)),
    label   = paste0("tab:reg-", gsub("_", "-", slug(demographic))),
    align   = paste0("l", strrep("c", length(models))),
    midrule_before = which(df$part == "gof")[1],
    size    = "\\footnotesize",
    tabcolsep = "4pt",
    notes   = paste("Standard errors in parentheses.",
                    "$^{+}$ p $<$ 0.1, $^{*}$ p $<$ 0.05, $^{**}$ p $<$ 0.01, $^{***}$ p $<$ 0.001.",
                    "Reference categories: spouse employed full-time; own status employed full-time.")
  )
}

## ---- B: variance function parameters --------------------------------------
write_variance_tex <- function(fitK, demographic) {
  body <- cbind(tex_escape(names(fitK)),
                tex_number(sf3(sapply(fitK, `[[`, "phi"))),
                tex_number(sf3(sapply(fitK, `[[`, "p"))))
  tex_table(
    body, header = c("Category", "$\\phi$", "$p$"),
    caption = paste0("Variance parameter estimates, $\\mathrm{Var}(Y \\mid \\mu) = \\phi\\mu^p$: ", pretty_demo(demographic)),
    label   = paste0("tab:var-", gsub("_", "-", slug(demographic))),
    align   = "lcc"
  )
}

## ---- C: Pearson-residual correlation matrix --------------------------------
write_correlation_tex <- function(fitK, demographic) {
  cats <- setdiff(names(fitK), "Total")
  ord  <- fitK[[cats[1]]]$hid
  PR   <- sapply(cats, function(ctg) fitK[[ctg]]$pr[match(ord, fitK[[ctg]]$hid)])
  if (anyNA(PR)) stop("Missing values found in residual matrix")
  R    <- cor(PR)
  body <- cbind(tex_escape(cats), matrix(tex_number(sf3(R)), nrow(R)))
  tex_table(
    body, header = c("", stack_header(tex_escape(cats))),
    caption = paste0("Pearson-residual correlation matrix: ", pretty_demo(demographic)),
    label   = paste0("tab:cor-", gsub("_", "-", slug(demographic))),
    align   = paste0("l", strrep("c", length(cats)))
  )
}

## ---- all tables + combined document ----------------------------------------
write_tables_for <- function(fitK, demographic) {
  dir.create(reg_table_path, showWarnings = FALSE)
  base <- paste0(reg_table_path, slug(demographic))
  writeLines(write_regression_tex(fitK, demographic),  paste0(base, "_A_regression.tex"))
  writeLines(write_variance_tex(fitK, demographic),    paste0(base, "_B_variance.tex"))
  writeLines(write_correlation_tex(fitK, demographic), paste0(base, "_C_correlation.tex"))
}

write_all_tables <- function(fitRegression) {
  for (d in names(fitRegression)) write_tables_for(fitRegression[[d]], d)

  ## per demographic: the regression table on one page, then the variance and
  ## correlation tables together on the next page
  demo_pages <- unlist(lapply(names(fitRegression), function(d) {
    base <- slug(d)
    c(paste0("\\section{", pretty_demo(d), "}"),
      "\\subsection{Regression estimates}",
      paste0("\\input{", base, "_A_regression}"),
      "\\clearpage",
      "\\subsection{Variance parameters and residual correlations}",
      paste0("\\input{", base, "_B_variance}"),
      paste0("\\input{", base, "_C_correlation}"),
      "\\clearpage")
  }))

  writeLines(c(
    "\\documentclass[11pt]{article}",
    "\\usepackage[margin=1in]{geometry}",
    "\\usepackage{booktabs}",
    "\\begin{document}",
    "\\begin{titlepage}",
    "\\centering",
    "\\vspace*{0.3\\textheight}",
    "{\\LARGE Time use regressions: estimates by demographic group\\par}",
    "\\vspace{1.5em}",
    "{\\large Quasi-Poisson models (log link) of weekly hours, ATUS 2003--2024\\par}",
    "\\vspace{1.5em}",
    "{\\large \\today\\par}",
    "\\end{titlepage}",
    "\\tableofcontents",
    "\\clearpage",
    demo_pages,
    "\\end{document}"
  ), paste0(reg_table_path, "regression_tables.tex"))
  invisible(names(fitRegression))
}

## =============================================================================
## Build tables and PDF
## =============================================================================

fitRegression <- readRDS("Regression/qp_regressions.rds")
write_all_tables(fitRegression)

## compile from inside RegressionTables/ (the \input{} paths are relative to it)
compile_pdf(reg_table_path, "regression_tables.tex")
