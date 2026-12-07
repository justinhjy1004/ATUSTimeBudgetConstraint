# Data Cleaning for ATUS

## Load Libraries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, 
  tidyr, 
  readr
)

## Paramaters
#path <- "/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/"
path <- "Data/"

## Load Data
rosters    <- read.csv(paste0(path, "Roster/atusrost_0324.dat"), header=TRUE)
respondent <- read.csv(paste0(path, "Respondent/atusresp_0324.dat"), header=TRUE)
activities <- read.csv(paste0(path, "Activity/atusact_0324.dat"), header=TRUE)
cps <- read_csv(
  paste0(path, "CPS/atuscps_0324.dat"),
  col_select = c("TUCASEID", "TULINENO", "HETENURE", "PEMLR", "PEIO1COW", "PEIO1OCD", "PEIO1ICD", "PEHRUSL1", "PRERNWA", "PENLFACT")
)

## Clean ROSTER [info about each individual]
rosters <- rosters |>
  transmute(
    hhid  = TUCASEID,
    id    = TULINENO,
    terrp = TERRP,
    age   = TEAGE,
    sex   = ifelse(TESEX == 1, "male", "female"),
    relation = case_when(
      TERRP  < 22 ~ "parent",
      TERRP  < 24 ~ "child",
      TERRP == 24 ~ "grandparent",
      TERRP  < 27 ~ "relative",
      TERRP == 27 ~ "child",
      TERRP == 40 ~ "child",
      .default = "other"
    )
  )

## Obtain Household Characteristics
hhs <- rosters |>
  mutate(
    minor     = age < 18,
    minor_age = ifelse(minor, age, NA),
    spouses   = relation == "parent"
  ) |>
  group_by(hhid) |>
  summarize(
    married  = sum(spouses),
    n_child  = sum(minor),
    n_total  = n(),
    youngest = min(minor_age, na.rm=TRUE)
  ) |>
  transmute(
    hhid,
    married  = married > 1,
    n_child,
    n_other  = n_total - n_child - 1 - ifelse(married, 1, 0),
    youngest = ifelse(is.infinite(youngest), 0, youngest)
  )

## Group ACTIVITIES

## Work and Studies
work_and_related_activities <- c(050101, 050102, 050103, 050189, 050201, 050202, 050203, 050204, 050289, 050301, 050302, 050303, 050304, 050389, 050403, 050404, 050405, 050481, 050499, 059999)
edu_and_related_activities <- c(060101, 060102, 060103, 060104, 060199, 060201, 060202, 060203, 060289, 060301, 060302, 060303, 060399, 060401, 060402, 060403, 060499, 069999)
work_travel <- c(180501, 180502, 180589)
edu_travel <- c(180601, 180682, 180699)

# ATUS pet-related activity and travel codes
pet_codes <- c(20601, 20602, 20681, 20699, 80701, 80702, 180280, 180806, 180807)

act <- list(
  "Inside Housework" = c(20101, 20102, 20103, 20104, 20199, 20201, 20202, 20203, 20299),
  "Maintenance" = c(20301, 20302, 20303, 20399, 20401, 20402, 20499, 20501, 20502, 20599, 20681, 20699, 20701, 20799, 20801, 20899),
  "Errands" = c(180280, 180701, 180782, 180802, 180803, 180806, 180807, 180899, 180901, 180902, 180903, 180904, 180905, 180999, 181081, 80701, 80702, 80799, 90101, 90102, 90103, 90104, 90199, 90201, 90202, 90299, 90301, 90302, 90399, 90401, 90402, 90499, 90501, 90599, 99999, 160105, 160106, 160107, 20901, 20902, 20903, 20905, 20999, 29999, 80101, 80102, 80199, 80201, 80202, 80203, 80299, 80301, 80302, 80399, 80601, 80699, 100102, 70101, 70102, 70103, 70104, 70105, 70199, 70201, 70299, 70301, 70399, 79999, 160104),
  ## care travel (180381, 180382, 180399, 180801) is excluded, as in the DVD (Table 396)
  "Childcare" = c(30101:30105, 30108:30112, 30186, 30199, 30201:30204, 30299, 30301:30303, 30399),
  "Adultcare" = c(30401:30405, 30499, 30501:30504, 30599, 39999),
  "Work and Studies" = c(work_and_related_activities, edu_and_related_activities, work_travel, edu_travel)
)

act_env <- new.env()
for (a in names(act)){
  for (i in as.character(act[[a]])) act_env[[i]] <- a
}

activities <- activities |>
  transmute(
    hhid = TUCASEID, aid = TUACTIVITY_N, minutes = TUACTDUR24, 
    has_pet = TRCODEP %in% pet_codes, 
    category = sapply(as.character(TRCODEP), function(i){
      val <- act_env[[i]]
      if (is.null(val)) return(NA)
      return(val)
    })
  ) |>
  na.omit()

## Generate indicator of taking care of pets
has_pets <- activities |>
  group_by(hhid) |>
  summarize(has_pet = sum(has_pet)) |>
  mutate(has_pet = ifelse(has_pet > 0, 1, 0))

## Homeownership indicator
home_ownership <- cps |>
  distinct(TUCASEID, HETENURE) |>
  transmute(
    hhid = TUCASEID,
    homeowner = ifelse(HETENURE == 1, 1, 0)
  )

## Reason for not being in the labor force, from the CPS interview (respondent = line 1).
## ATUS itself only records "not in labor force" (TELFS = 5) without a reason.
cps_nilf <- cps |>
  filter(TULINENO == 1) |>
  select(TUCASEID, PEMLR, PENLFACT)

## Clean RESPONDENT (Updated to include spouse diary-day employment)
personal <- respondent |>
  left_join(cps_nilf, by = "TUCASEID") |>
  transmute(
    hhid = TUCASEID,
    id   = TULINENO,
    year = TUYEAR,
    employed    = TELFS < 3,
    labor_force = TELFS < 5,
    in_school   = TESCHENR == 1,
    ## own labor-force status: ATUS for employed / unemployed / NILF and full- vs
    ## part-time (refers to the diary week), CPS for the reason of NILF
    status = case_when(
      TELFS %in% 1:2 & TRDPFTPT == 2  ~ "part-time",
      TELFS %in% 1:2                  ~ "full-time",
      TELFS %in% 3:4                  ~ "unemployed",
      PEMLR == 5                      ~ "retired",
      PEMLR == 6 | PENLFACT %in% 1:2  ~ "disabled",      # disabled or ill
      PENLFACT == 3                   ~ "in school",
      PENLFACT == 4                   ~ "homemaker",
      .default                        = "other NILF"     # incl. employed/unemployed at CPS but NILF at ATUS
    ),
    part_time   = ifelse(employed, TRDPFTPT == 2, 0),
    hours       = ifelse(employed, TEERNHRO, 0),
    hours       = ifelse(hours < 0 | !part_time, 40, hours),
    weight      = ifelse(year == 2020, TU20FWGT, TUFNWGTP),
    # Spousal employment on ATUS diary day
    spouse_employed = case_when(
      TESPEMPNOT == 1 ~ 1,
      TESPEMPNOT == 2 ~ 0,
      .default = NA_real_
    ),
    spouse_status = case_when(
      TESPEMPNOT == 1 & TRSPFTPT == 2 ~ "part-time",
      TESPEMPNOT == 1 ~ "full-time",
      TESPEMPNOT == 2 ~ "not employed",
      .default = NA_character_
    ),
    spouse_hours = ifelse(TESPUHRS > 0, TESPUHRS, NA)
  ) |>
  transmute(
    hhid, id, year, weight, in_school,
    status = factor(status, levels = c("full-time", "part-time", "unemployed", "retired",
                                       "disabled", "in school", "homemaker", "other NILF")),
    spouse_employed,
    spouse_status,
    spouse_hours
  )

## Selecting the person with first first ID that 
## participates in ATUS
characteristics <- filter(rosters, id == 1) |>
  select(hhid, age, sex)

## Combine
atus <- activities |>
  group_by(hhid, category) |>
  summarize(total = sum(minutes) / 60 * 7) |>             # minutes measured by day, divided by 60 to get hours, multiplied by 7 for week
  pivot_wider(names_from = "category", values_from = "total", values_fill = 0) |>
  ungroup() |>
  ## keep respondents with no minutes in any category (all zeros), as the DVD does
  right_join(distinct(respondent, hhid = TUCASEID), by = "hhid") |>
  mutate(across(-hhid, ~ coalesce(.x, 0))) |>
  pivot_longer(cols = -hhid, names_to = "category", values_to = "hours") |>
  left_join(hhs, by = "hhid") |>
  left_join(select(personal, -id), by = "hhid") |>
  left_join(characteristics, by = "hhid") |>
  left_join(has_pets, by="hhid") |>
  left_join(home_ownership, by="hhid")

atus$spouse_status <- ifelse(is.na(atus$spouse_status), "no spouse", atus$spouse_status)
atus$has_pet       <- ifelse(is.na(atus$has_pet), 0, atus$has_pet)   # no categorized activity -> no pet care

atus$n_other <- ifelse (atus$n_other < 0, 0, atus$n_other)
atus$active  <- as.numeric(atus$status %in% c("full-time", "part-time", "unemployed"))
atus$married <- as.numeric(atus$married)

## pivot the Work and Studies row into a columm for regression
atus %>%
  group_by(hhid) %>%
  mutate(
    work_and_studies_hours = hours[category == "Work and Studies"]
  ) %>%
  ungroup() %>%
  filter(category != "Work and Studies") -> atus

save(atus, file = paste0(path, "atus.rda"))
