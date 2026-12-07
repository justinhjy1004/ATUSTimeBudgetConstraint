## ============================================================================
## Extract the demographic tables (1-385) and the activity-code tables
## (386-412) from The Dollar Value of a Day 2023 (DVD2023.pdf)
##
## Outputs
##   Data/dvd_tables.csv      one row per DVD table x DVD time-use category:
##                            y_dvd (weekly hours, CI, participation) and the
##                            cell definition / reported averages (X_dvd)
##   Data/dvd_activity_codes.csv  ATUS 6-digit codes behind each DVD category
##
## Requires the `pdftotext` command line tool (poppler-utils)
## ============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, tidyr, readr, stringr, purrr)

pdf_path <- "DataDictionary/DVD2023.pdf"
txt_path <- tempfile(fileext = ".txt")
system2("pdftotext", c("-layout", shQuote(pdf_path), shQuote(txt_path)))
lines <- gsub("\f", "", readLines(txt_path, warn = FALSE), fixed = TRUE)   # drop page-break chars

## numeric parser: "$1,234.5" / "21.5%" / "n/a" -> numeric
num <- function(x) suppressWarnings(as.numeric(gsub("[$,%]", "", x)))

## ----------------------------------------------------------------------------
## 1. Demographic tables
## ----------------------------------------------------------------------------

dvd_categories <- c(
  "Inside Housework", "Food Cooking & Clean-up", "Pets, Home & Vehicles",
  "Household Management", "Shopping", "Obtaining Services",
  "Travel for Household Activity", "Household Production",
  "Household Children", "Household Adults", "Non-Household Members",
  "Travel for Household Members", "Travel for Non-Household Members",
  "Caring and Helping",
  "Eating & Drinking", "Personal Health Care", "Grooming", "Sleeping",
  "Private, Personal, or N/A", "Personal Time",
  "Socializing", "Passive Leisure", "Active Leisure", "Attendance Leisure",
  "Religious Activities", "Volunteering", "Travel Related to Leisure", "Leisure",
  "Working at Job", "Educational Activities", "Commuting to Work or School",
  "Work and Education"
)
value_cols <- c("weekly_hours", "hourly_value", "dollar_value", "secondary_childcare",
                "with_family", "at_home", "alone", "participation", "ci_lower", "ci_upper")

## header lines of the tables themselves (not the table of contents)
starts  <- grep("^Table ([0-9]+)\\. ", lines)
tab_ids <- as.integer(str_match(lines[starts], "^Table ([0-9]+)\\.")[, 2])
keep    <- tab_ids <= 385
starts  <- starts[keep]; tab_ids <- tab_ids[keep]
stopifnot(identical(tab_ids, 1:385))
ends    <- c(starts[-1] - 1, grep("^Table 386\\. ", lines) - 1)

## parse the title "Married women, Employed full-time, Spouse employed, Ages 45 through 54, Living with spouse only"
parse_title <- function(title) {
  p <- str_trim(str_split(title, ",")[[1]])
  out <- list(marital = NA, sex = NA, emp_status = NA, spouse_emp = NA,
              age_group = NA, child_group = NA)
  if (str_detect(p[1], "^(Married|Single) ")) {
    out$marital    <- tolower(word(p[1], 1))
    out$sex        <- ifelse(str_detect(p[1], "women"), "female", "male")
    out$emp_status <- p[2]
    if (out$marital == "married") {
      out$spouse_emp  <- p[3]
      out$age_group   <- p[4]
      out$child_group <- p[5]
    } else {
      out$age_group   <- p[3]
      out$child_group <- p[4]
    }
  } else {                                   # summary tables 366-385: "Men, ages 15 & over"
    out$sex       <- ifelse(p[1] == "Women", "female", "male")
    out$age_group <- p[2]
  }
  out
}

## turn an age-group label into [age_min, age_max]
## (ATUS top-codes age at 80/85, so 85 stands for "and over")
age_bounds <- function(a) {
  a <- tolower(a)
  n <- as.numeric(str_extract_all(a, "[0-9]+")[[1]])
  if (is.na(a) || a == "all ages")      c(15, 85)
  else if (str_detect(a, "less than"))  c(15, n[1] - 1)
  else if (str_detect(a, "under age"))  c(15, n[1] - 1)
  else if (str_detect(a, "& over"))     c(n[1], 85)
  else if (str_detect(a, "through| to ")) n[1:2]
  else stop("unknown age group: ", a)
}

parse_table <- function(id, s, e) {
  tl    <- lines[s:e]
  title <- str_remove(tl[1], "^Table [0-9]+\\. ") |> str_trim()

  ## category rows
  rows <- map_dfr(dvd_categories, function(cat) {
    pat <- paste0("^\\s*", str_replace_all(cat, "([().&,])", "\\\\\\1"), "\\s{2,}")
    l   <- tl[str_detect(tl, pat)]
    if (length(l) != 1) stop(sprintf("Table %d: %d lines for '%s'", id, length(l), cat))
    vals <- str_split(str_trim(str_remove(l, pat)), "\\s+")[[1]]
    if (length(vals) != length(value_cols)) stop(sprintf("Table %d: bad row '%s'", id, cat))
    as_tibble(setNames(as.list(num(vals)), value_cols)) |> mutate(dvd_category = cat, .before = 1)
  })

  ## footer statistics
  grab <- function(pattern, pos = 1) {
    l <- tl[str_detect(tl, pattern)]
    if (length(l) == 0) return(NA_real_)
    v <- str_extract_all(str_remove(l[1], paste0("^.*?", pattern)), "[$]?[0-9][0-9,]*\\.?[0-9]*%?")[[1]]
    num(v[pos])
  }
  pop_line <- tl[str_detect(tl, "Population \\(1,000s\\)")]
  pop_or   <- num(str_extract_all(str_remove(pop_line, "^.*Population \\(1,000s\\)"), "[0-9][0-9,]*")[[1]])

  t <- parse_title(title)
  b <- age_bounds(t$age_group)
  tibble(
    table_id = id, title = title, !!!t,
    age_min = b[1], age_max = b[2],
    population       = grab("Avg\\. Size of U\\.S\\. Pop\\. in 2003-2023"),
    n_respondents    = grab("ATUS Respondents in 2003-2023"),
    avg_age          = grab("Average Age"),
    avg_age_lo       = grab("Average Age", 2),
    avg_age_hi       = grab("Average Age", 3),
    age_p05          = grab("5th Percentile Age"),
    age_p95          = grab("95th Percentile Age"),
    median_wage      = grab("Median wage w/ benefits"),
    household_size   = grab("Household Size"),
    adult_count      = grab("Adult count"),
    child_count      = grab("Young children count"),
    pop_owners_k     = pop_or[1],
    pop_renters_k    = pop_or[2]
  ) |>
    mutate(homeowner_share = pop_owners_k / (pop_owners_k + pop_renters_k)) |>
    bind_cols(rows |> select(dvd_category, weekly_hours) |>
                filter(dvd_category %in% c("Working at Job", "Educational Activities",
                                           "Commuting to Work or School")) |>
                summarize(work_and_studies_hours = sum(weekly_hours))) |>
    cross_join(rows)
}

dvd_tables <- pmap_dfr(list(tab_ids, starts, ends), parse_table)

## sanity checks: the subgroup rows add up to their major-category rows, and
## all 32 rows (minus majors) add to 168
chk <- dvd_tables |>
  group_by(table_id) |>
  summarize(
    hp  = sum(weekly_hours[dvd_category %in% dvd_categories[1:7]]) - weekly_hours[dvd_category == "Household Production"],
    tot = sum(weekly_hours[!dvd_category %in% c("Household Production", "Caring and Helping",
                                                "Personal Time", "Leisure", "Work and Education")])
  )
stopifnot(all(abs(chk$hp) < 0.06), all(abs(chk$tot - 168) < 0.15))
stopifnot(!anyNA(dvd_tables$n_respondents), !anyNA(dvd_tables$avg_age),
          !anyNA(dvd_tables$weekly_hours), !anyNA(dvd_tables$age_min))

write_csv(dvd_tables, "Data/dvd_tables.csv")
cat("Wrote Data/dvd_tables.csv:", n_distinct(dvd_tables$table_id), "tables,",
    nrow(dvd_tables), "rows\n")

## ----------------------------------------------------------------------------
## 2. Activity-code tables (386-412): which ATUS codes make up each category
## ----------------------------------------------------------------------------

code_starts <- grep("^Table (38[6-9]|39[0-9]|40[0-9]|41[0-2])\\. ", lines)
code_ids    <- as.integer(str_match(lines[code_starts], "^Table ([0-9]+)\\.")[, 2])
code_names  <- str_match(lines[code_starts], "^Table [0-9]+\\. (.*): Activities and Valuation")[, 2]
code_ends   <- c(code_starts[-1] - 1, length(lines))

dvd_codes <- pmap_dfr(list(code_ids, code_names, code_starts, code_ends), function(id, nm, s, e) {
  m <- str_match(lines[s:e], "^\\s*([0-9]{6}): (.*)$")
  m <- m[!is.na(m[, 1]), , drop = FALSE]
  tibble(table_id = id, dvd_category = nm, code = m[, 2], description = str_trim(m[, 3]))
}) |>
  filter(!is.na(dvd_category)) |>      # "continued" pages have no name; their codes repeat
  distinct(code, .keep_all = TRUE)

write_csv(dvd_codes, "Data/dvd_activity_codes.csv")
cat("Wrote Data/dvd_activity_codes.csv:", nrow(dvd_codes), "codes in",
    n_distinct(dvd_codes$dvd_category), "categories\n")
