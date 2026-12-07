## ============================================================================
## DVD vs. regression estimates
##
## For every DVD demographic table (1-385) we compare the DVD weekly hours
## (y_dvd) to what our quasi-Poisson regressions (Regression/qp_regressions.rds)
## imply for the same group of people (y_reg).
##
##   y_dvd       DVD weekly hours, DVD subgroups summed into our 5 categories
##   y_raw_dvd   our weighted mean of the DVD categories (DVD activity codes),
##               for the respondents we assign to the DVD cell. Should equal
##               y_dvd: this validates the cell definitions below.
##   y_raw       our weighted mean of OUR categories (our activity codes) for
##               the same respondents. y_raw - y_raw_dvd = activity-code mapping
##               difference
##   y_reg       (main) mean over the cell's respondents of each respondent's
##               model prediction  -> y_reg - y_raw = model (mis)fit
##   y_plugin    (secondary) prediction at the DVD-reported average X of the
##               cell (age, work hours, homeownership, child count); X the DVD
##               does not report (pets, spouse status mix, youngest child,
##               model mix) is taken from the microdata cell
##
## The model covariates include own labor-force status (`status`, 00_): ATUS
## for employed / unemployed / NILF and full- vs part-time, CPS for the reason
## of NILF. The DVD cell assignment below uses the CPS-only definition.
##
## Requires: Data/atus.rda (00_), Regression/qp_regressions.rds (01a_),
##           Data/dvd_tables.csv + Data/dvd_activity_codes.csv (04a_)
## ============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, 
  tidyr, 
  readr, 
  purrr, 
  stringr )

## Point to the path
path    <- "Data/"
out_dir <- "Regression/dvd_comparison/"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

## Using the years in the DVD
years   <- 2003:2023                
our_cat <- c(
  "Inside Housework", 
  "Maintenance", 
  "Errands", 
  "Childcare", 
  "Adultcare")

## Mapping DVD subgroup to our category 
## ("Travel for Household Members" and the
## non-household caring categories are omitted since they are not included)
dvd_map <- c(
  "Inside Housework"              = "Inside Housework",
  "Food Cooking & Clean-up"       = "Inside Housework",
  "Pets, Home & Vehicles"         = "Maintenance",
  "Household Management"          = "Errands",
  "Shopping"                      = "Errands",
  "Obtaining Services"            = "Errands",
  "Travel for Household Activity" = "Errands",
  "Household Children"            = "Childcare",
  "Household Adults"              = "Adultcare"
)
## DVD activity-code table -> DVD subgroup row name
code_table_map <- setNames(names(dvd_map), 386:394)

## ----------------------------------------------------------------------------
## 1. DVD data
## ----------------------------------------------------------------------------

dvd <- read_csv(paste0(path, "dvd_tables.csv"), show_col_types = FALSE)
dvd_codes <- read_csv(paste0(path, "dvd_activity_codes.csv"), show_col_types = FALSE,
                      col_types = cols(code = col_integer())) |>
  filter(table_id %in% 386:394) |>
  mutate(dvd_category = code_table_map[as.character(table_id)],
         category     = dvd_map[dvd_category])

cells <- distinct(dvd, table_id, title, marital, sex, emp_status, spouse_emp,
                  age_group, child_group, age_min, age_max, n_respondents,
                  avg_age, child_count, homeowner_share, work_and_studies_hours)

y_dvd <- dvd |>
  filter(dvd_category %in% names(dvd_map)) |>
  mutate(category = dvd_map[dvd_category],
         se = (ci_upper - ci_lower) / (2 * 1.96)) |>
  group_by(table_id, category) |>
  summarize(y_dvd = sum(weekly_hours),
            se_dvd = sqrt(sum(se^2, na.rm = TRUE)),   # approx: ignores covariance between subgroups
            .groups = "drop")

y_dvd <- bind_rows(
  y_dvd,
  y_dvd |> group_by(table_id) |>
    summarize(category = "Total", y_dvd = sum(y_dvd), se_dvd = sqrt(sum(se_dvd^2)), .groups = "drop")
)

## ----------------------------------------------------------------------------
## 2. Respondent-level frame (all ATUS respondents 2003-2023)
## ----------------------------------------------------------------------------

resp <- read_csv(paste0(path, "Respondent/atusresp_0324.dat"), show_col_types = FALSE,
                 col_select = c(TUCASEID, TUYEAR, TUFNWGTP, TU20FWGT, TELFS, TRDPFTPT, TRSPPRES,
                                TESPEMPNOT, TRSPFTPT, TRCHILDNUM, TRYHHCHILD, TRNUMHOU))
rost <- read_csv(paste0(path, "Roster/atusrost_0324.dat"), show_col_types = FALSE)
cps  <- read_csv(paste0(path, "CPS/atuscps_0324.dat"), show_col_types = FALSE,
                 col_select = c(TUCASEID, TULINENO, HETENURE, PEMLR, PRFTLF, PENLFACT, PRTAGE, HRNUMHOU))
acts <- read_csv(paste0(path, "Activity/atusact_0324.dat"), show_col_types = FALSE,
                 col_select = c(TUCASEID, TRCODEP, TUACTDUR24),
                 col_types = cols(TRCODEP = col_integer(), .default = col_double()))

## model covariates, built with the same rules as 00_clean_ATUS.R
roster_hh <- rost |>
  group_by(TUCASEID) |>
  summarize(n_child  = sum(TEAGE < 18),
            youngest = if (any(TEAGE < 18)) min(TEAGE[TEAGE < 18]) else 0,
            .groups = "drop")

people <- resp |>
  filter(TUYEAR %in% years) |>
  left_join(filter(rost, TULINENO == 1) |> select(TUCASEID, age = TEAGE, TESEX), by = "TUCASEID") |>
  left_join(filter(cps,  TULINENO == 1) |> select(TUCASEID, PEMLR, PRFTLF, PENLFACT, PRTAGE, HRNUMHOU), by = "TUCASEID") |>
  left_join(cps |> distinct(TUCASEID, HETENURE) |> distinct(TUCASEID, .keep_all = TRUE), by = "TUCASEID") |>
  left_join(roster_hh, by = "TUCASEID") |>
  transmute(
    hhid   = TUCASEID,
    year   = TUYEAR,
    weight = ifelse(year == 2020, TU20FWGT, TUFNWGTP),
    sex    = ifelse(TESEX == 1, "male", "female"),
    age,
    ## --- model covariates (00_ rules) ---
    homeowner     = ifelse(HETENURE == 1, 1, 0),
    spouse_status = case_when(
      TESPEMPNOT == 1 & TRSPFTPT == 2 ~ "part-time",
      TESPEMPNOT == 1                 ~ "full-time",
      TESPEMPNOT == 2                 ~ "not employed",
      .default = "no spouse"),
    status = case_when(
      TELFS %in% 1:2 & TRDPFTPT == 2  ~ "part-time",
      TELFS %in% 1:2                  ~ "full-time",
      TELFS %in% 3:4                  ~ "unemployed",
      PEMLR == 5                      ~ "retired",
      PEMLR == 6 | PENLFACT %in% 1:2  ~ "disabled",
      PENLFACT == 3                   ~ "in school",
      PENLFACT == 4                   ~ "homemaker",
      .default                        = "other NILF"),
    n_child, youngest,
    ## --- DVD cell variables ---
    ## These rules reproduce the DVD respondent counts (see
    ## cell_definition_check.csv): "married" includes unmarried partners and
    ## own labor-force status comes from the CPS interview (2-5 months before
    ## the diary day), not from the ATUS interview.
    married   = TRSPPRES %in% 1:2,
    spouse_emp_dvd = case_when(TESPEMPNOT == 1 ~ "Spouse employed",
                               TESPEMPNOT == 2 ~ "Spouse not employed"),
    emp_status_dvd = case_when(
      PEMLR %in% 1:2 & PRFTLF == 1 ~ "Employed full-time",
      PEMLR %in% 1:2               ~ "Employed part-time",
      PEMLR %in% 3:4               ~ "Unemployed",
      PEMLR == 5                   ~ "Retired",
      PEMLR == 6 | PENLFACT %in% 1:2 ~ "Disabled and unable to work",   # disabled or ill
      PENLFACT == 3                ~ "In school full-time",
      PENLFACT == 4                ~ "Homemaker not in labor force"),
    hh_children  = TRCHILDNUM,
    youngest_hh  = ifelse(TRCHILDNUM > 0, TRYHHCHILD, NA),
    age_dvd      = PRTAGE,           # DVD age bands use the CPS age
    hh_size      = HRNUMHOU
  )

## hours by OUR categories + model covariates computed from the diary, from
## atus.rda. 00_ keeps every respondent, so all should be found
## (share_in_atus_rda = 1); the coalesce() below is only a safeguard.
load(paste0(path, "atus.rda"))
atus_w <- atus |>
  select(hhid, category, hours, work_and_studies_hours, has_pet,
         n_child_00 = n_child, youngest_00 = youngest, spouse_status_00 = spouse_status,
         homeowner_00 = homeowner, age_00 = age, status_00 = status) |>
  pivot_wider(names_from = category, values_from = hours)

people <- people |>
  left_join(atus_w, by = "hhid") |>
  mutate(in_atus_rda = !is.na(work_and_studies_hours),
         across(c(all_of(our_cat), work_and_studies_hours, has_pet), ~ coalesce(.x, 0)))

## check that the rebuilt covariates match 00_ for respondents in atus.rda
chk <- people |> filter(in_atus_rda)
stopifnot(all(chk$n_child == chk$n_child_00), all(chk$youngest == chk$youngest_00),
          all(chk$spouse_status == chk$spouse_status_00), all(chk$age == chk$age_00),
          all(chk$status == as.character(chk$status_00)),
          all(chk$homeowner == chk$homeowner_00 | (is.na(chk$homeowner) & is.na(chk$homeowner_00))))

people <- select(people, -ends_with("_00"))

## hours by DVD categories (DVD activity codes), mapped to our categories
dvd_hours <- acts |>
  filter(TUCASEID %in% people$hhid) |>
  inner_join(select(dvd_codes, code, category), by = c("TRCODEP" = "code")) |>
  group_by(hhid = TUCASEID, category) |>
  summarize(hours = sum(TUACTDUR24) / 60 * 7, .groups = "drop") |>
  pivot_wider(names_from = category, values_from = hours, names_prefix = "dvd_")

people <- people |>
  left_join(dvd_hours, by = "hhid") |>
  mutate(across(paste0("dvd_", our_cat), ~ coalesce(.x, 0)))

## ----------------------------------------------------------------------------
## 3. Model predictions for every respondent
## ----------------------------------------------------------------------------

models <- readRDS("Regression/qp_regressions.rds")

people <- people |>
  mutate(model = paste(sex, "-", ifelse(n_child > 0, "with children", "no children")))

predict_cat <- function(df, ctg) {
  out <- numeric(nrow(df))
  for (m in unique(df$model)) {
    i   <- df$model == m
    fit <- models[[m]][[ctg]]
    out[i] <- if (is.null(fit)) 0 else predict(fit, newdata = df[i, ], type = "response")
  }
  out
}
for (ctg in c(our_cat, "Total")) people[[paste0("pred_", ctg)]] <- predict_cat(people, ctg)
people$Total     <- rowSums(people[our_cat])
people$dvd_Total <- rowSums(people[paste0("dvd_", our_cat)])

## Respondents with missing covariates (homeowner NA) cannot be predicted
people <- people |> mutate(predictable = !is.na(pred_Total))

## ----------------------------------------------------------------------------
## 4. Assign respondents to DVD cells
## ----------------------------------------------------------------------------

in_cell <- function(cell, p) {
  ok <- p$sex == cell$sex & p$age_dvd >= cell$age_min & p$age_dvd <= cell$age_max
  if (!is.na(cell$marital)) ok <- ok & (p$married == (cell$marital == "married"))
  if (!is.na(cell$emp_status)) ok <- ok & (p$emp_status_dvd %in% cell$emp_status)
  if (!is.na(cell$spouse_emp) && cell$spouse_emp != "Regardless of spousal employment")
    ok <- ok & (p$spouse_emp_dvd %in% cell$spouse_emp)
  if (!is.na(cell$child_group)) {
    cg <- cell$child_group
    ok <- ok & switch(cg,
      "Minor children in home"    = p$hh_children > 0,
      "No minor children in home" = p$hh_children == 0,
      "Living alone"              = p$hh_size == 1,
      "Living with spouse only"   = p$hh_size == 2 & p$married,
      {
        r <- as.numeric(str_extract_all(cg, "[0-9]+")[[1]])
        p$hh_children > 0 & p$youngest_hh >= r[1] & p$youngest_hh <= r[2]
      })
  }
  ok & !is.na(ok)
}

wmean <- function(x, w) sum(x * w) / sum(w)

cell_results <- map_dfr(seq_len(nrow(cells)), function(k) {
  cell <- cells[k, ]
  p    <- people[in_cell(cell, people), ]
  pp   <- p[p$predictable, ]

  ## plug-in prediction at the DVD averages (secondary approach)
  plugin <- sapply(c(our_cat, "Total"), function(ctg) {
    if (nrow(pp) == 0) return(NA_real_)
    mix <- pp |>
      group_by(model, spouse_status, status) |>
      summarize(w = sum(weight), youngest = wmean(youngest, weight), .groups = "drop") |>
      mutate(w = w / sum(w))
    share_kids <- sum(mix$w[grepl("with children", mix$model)])
    sum(map_dbl(seq_len(nrow(mix)), function(j) {
      fit <- models[[mix$model[j]]][[ctg]]
      if (is.null(fit)) return(0)
      nd <- tibble(age = cell$avg_age, work_and_studies_hours = cell$work_and_studies_hours,
                   has_pet = wmean(pp$has_pet, pp$weight), homeowner = cell$homeowner_share,
                   spouse_status = mix$spouse_status[j], status = mix$status[j],
                   n_child = if (share_kids > 0) cell$child_count / share_kids else 0,
                   youngest = mix$youngest[j])
      mix$w[j] * predict(fit, newdata = nd, type = "response")
    }))
  })

  tibble(
    table_id   = cell$table_id,
    n_ours     = nrow(p),
    n_ours_pred = nrow(pp),
    share_in_atus_rda = if (nrow(p)) wmean(p$in_atus_rda, p$weight) else NA,
    avg_age_ours = if (nrow(p)) wmean(p$age, p$weight) else NA,
    category   = c(our_cat, "Total"),
    y_raw_dvd  = if (nrow(p)) sapply(paste0("dvd_", category), function(v) wmean(p[[v]], p$weight)) else NA,
    y_raw      = if (nrow(p)) sapply(category, function(v) wmean(p[[v]], p$weight)) else NA,
    y_reg      = if (nrow(pp)) sapply(paste0("pred_", category), function(v) wmean(pp[[v]], pp$weight)) else NA,
    y_raw_pred = if (nrow(pp)) sapply(category, function(v) wmean(pp[[v]], pp$weight)) else NA,
    y_plugin   = plugin
  )
})

comparison <- cells |>
  select(table_id, title, marital, sex, emp_status, spouse_emp, age_group, child_group,
         n_respondents, avg_age) |>
  left_join(cell_results, by = "table_id") |>
  left_join(y_dvd, by = c("table_id", "category")) |>
  ## no-children cells: childcare is not modelled
  filter(!(category == "Childcare" & child_group %in%
             c("No minor children in home", "Living alone", "Living with spouse only"))) |>
  mutate(
    err_reg    = y_reg - y_dvd,
    err_plugin = y_plugin - y_dvd,
    err_raw    = y_raw - y_dvd,
    z_reg      = err_reg / se_dvd,
    category   = factor(category, levels = c(our_cat, "Total"))
  ) |>
  relocate(y_dvd, se_dvd, y_raw_dvd, y_raw, y_reg, y_plugin, .after = category)

write_csv(comparison, paste0(out_dir, "dvd_comparison.csv"))

## ----------------------------------------------------------------------------
## 5. Summaries
## ----------------------------------------------------------------------------

## (a) do our cells reproduce the DVD cells? (sample sizes and DVD-coded hours)
cell_check <- comparison |>
  group_by(category) |>
  summarize(
    share_n_exact         = mean(n_ours == n_respondents),
    share_n_within_1pct   = mean(abs(n_ours / n_respondents - 1) <= .01),
    mean_abs_diff_raw_dvd = mean(abs(y_raw_dvd - y_dvd), na.rm = TRUE),
    max_abs_diff_raw_dvd  = max(abs(y_raw_dvd - y_dvd), na.rm = TRUE),
    corr_raw_dvd          = cor(y_raw_dvd, y_dvd, use = "complete.obs")
  )

## (b) error summary by category
err_summary <- comparison |>
  pivot_longer(c(err_raw, err_reg, err_plugin), names_to = "estimate", values_to = "err") |>
  group_by(category, estimate) |>
  summarize(
    mean_y_dvd = mean(y_dvd),
    bias       = mean(err, na.rm = TRUE),
    mae        = mean(abs(err), na.rm = TRUE),
    rmse       = sqrt(mean(err^2, na.rm = TRUE)),
    corr       = cor(y_dvd + err, y_dvd, use = "complete.obs"),
    .groups = "drop"
  ) |>
  mutate(estimate = recode(estimate, err_raw = "raw mean (our codes)",
                           err_reg = "y_reg (avg prediction)", err_plugin = "y_plugin (at DVD means)"))

## (c) error by employment status (where does the model miss?)
err_by_status <- comparison |>
  filter(!is.na(emp_status)) |>
  group_by(category, emp_status) |>
  summarize(n_tables = n(), y_dvd = mean(y_dvd), y_raw = mean(y_raw), y_reg = mean(y_reg),
            bias_reg = mean(err_reg), .groups = "drop")

write_csv(cell_check,    paste0(out_dir, "cell_definition_check.csv"))
write_csv(err_summary,   paste0(out_dir, "error_summary.csv"))
write_csv(err_by_status, paste0(out_dir, "error_by_status.csv"))

print(cell_check)
print(err_summary, n = Inf)

## Tables, figures and the PDF report are built from these CSVs by
## 04c_dvd_comparison_tex.R

cat("\nOutputs written to", out_dir, "\n")
