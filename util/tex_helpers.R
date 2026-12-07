## ============================================================================
## Shared LaTeX helpers (booktabs tables, 3 significant figures, pdflatex)
## Sourced by 01b_regression_tables_tex.R and 02_atus_summary_stats.R
## ============================================================================

## 3 significant figures, keeping trailing zeros (0.0500, 1.20, 123)
sf3 <- function(x) {
  out <- formatC(signif(x, 3), digits = 3, format = "fg", flag = "#")
  out <- sub("\\.$", "", trimws(out))
  out[is.na(x)] <- ""
  out
}

## escape LaTeX special characters in plain text
tex_escape <- function(x) {
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("([&%$#_{}])", "\\\\\\1", x)
  x <- gsub("\\^", "\\\\textasciicircum{}", x)
  gsub("~", "\\\\textasciitilde{}", x)
}

## numbers: minus sign in math mode, significance stars as superscripts
tex_number <- function(x) {
  x <- sub("^-", "$-$", x)
  sub("(\\*+|\\+)$", "$^{\\1}$", x)
}

## two-line column header for multi-word names ("Inside Housework" -> Inside / Housework)
stack_header <- function(x) ifelse(grepl(" ", x),
  paste0("\\begin{tabular}[b]{@{}c@{}}", sub(" ", " \\\\\\\\ ", x), "\\end{tabular}"), x)

## file-name / label friendly version of a demographic, e.g. "female_with_children"
slug <- function(x) gsub("[^a-z0-9]+", "_", tolower(gsub(" - ", " ", x)))

## generic booktabs table writer
##   body: character matrix (already LaTeX), header: column names (LaTeX)
##   header_above: optional extra header line(s) above `header`, e.g. grouped
##     column labels: "& \\multicolumn{2}{c}{A} \\\\ \\cmidrule(lr){2-3}"
tex_table <- function(body, header, caption, label, align, notes = NULL,
                      midrule_before = integer(), size = "\\small", tabcolsep = NULL,
                      header_above = NULL) {
  rows <- apply(body, 1, paste, collapse = " & ")
  rows <- paste0(rows, " \\\\")
  for (i in rev(midrule_before)) rows <- append(rows, "\\midrule", after = i - 1)
  c("\\begin{table}[htbp]",
    "\\centering",
    size,
    if (!is.null(tabcolsep)) paste0("\\setlength{\\tabcolsep}{", tabcolsep, "}"),
    paste0("\\caption{", caption, "}"),
    paste0("\\label{", label, "}"),
    paste0("\\begin{tabular}{", align, "}"),
    "\\toprule",
    header_above,
    paste0(paste(header, collapse = " & "), " \\\\"),
    "\\midrule",
    rows,
    "\\bottomrule",
    "\\end{tabular}",
    if (!is.null(notes)) c("\\par\\smallskip", paste0("{\\footnotesize ", notes, "\\par}")),
    "\\end{table}",
    "")
}

## compile <dir>/<file> with pdflatex, run from inside <dir> so that relative
## \input{} / \includegraphics{} paths work; the compiled PDF is then moved to
## <out_dir> (default Output/, relative to the working directory of the caller)
compile_pdf <- function(dir, file, out_dir = "Output/") {
  if (!nzchar(Sys.which("pdflatex"))) {
    warning("pdflatex not found: wrote the .tex files only")
    return(invisible(FALSE))
  }
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  out_dir <- normalizePath(out_dir)
  pdf <- sub("\\.tex$", ".pdf", file)
  old_wd <- setwd(dir)
  on.exit(setwd(old_wd))
  ## two passes so that \ref{} cross-references resolve
  for (pass in 1:2) {
    status <- system2("pdflatex", c("-interaction=nonstopmode", "-halt-on-error", file), stdout = FALSE)
    if (status != 0) break
  }
  unlink(sub("\\.tex$", ".aux", file))
  if (status != 0) stop("pdflatex failed; see ", dir, sub("\\.tex$", ".log", file))
  dest <- file.path(out_dir, pdf)
  if (!file.rename(pdf, dest)) {
    file.copy(pdf, dest, overwrite = TRUE)
    unlink(pdf)
  }
  cat("Wrote", dest, "\n")
  invisible(TRUE)
}
