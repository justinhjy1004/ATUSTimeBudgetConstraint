# ATUS DVD Regression from Raw, 2003-2024

## Load Libraries
library(dplyr)
library(tidyr)

## EDIT: Change path and directory here
## Paramaters
#path <- "/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/"
setwd("/home/rstudio/atus")
path <- ""

## Load Data
rosters    <- read.csv(paste0(path, "Roster/atusrost_0324.dat"), header=TRUE)
respondent <- read.csv(paste0(path, "Respondent/atusresp_0324.dat"), header=TRUE)
activities <- read.csv(paste0(path, "Activity/atusact_0324.dat"), header=TRUE)
#who        <- read.csv("/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/Who/atuswho_0324.dat", header=TRUE)
#weights    <- read.csv("/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/Weights/atuswgts_0324.dat", header=TRUE)
#weights20  <- read.csv("/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/Weights_1920/atuswgtspan_1920.dat", header=TRUE)

## Clean ROSTER [info about each individual]
rosters <- rosters |>
  transmute(hhid = TUCASEID, id = TULINENO, age = TEAGE,
            sex = ifelse(TESEX == 1, "male", "female"),
            relation = case_when(
              TERRP  < 22 ~ "parent",
              TERRP  < 24 ~ "child",
              TERRP == 24 ~ "grandparent",
              TERRP  < 27 ~ "relative",
              TERRP == 27 ~ "child",
              TERRP == 40 ~ "child",
              .default = "other"
            ))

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

## Clean ACTIVITIES

# act <- list(
#   "Inside Housework" = c(20101, 20102, 20103, 20104, 20199),
#   "Food Cooking & Clean-up" = c(20201, 20202, 20203, 20299),
#   "Pets, Home & Vehicles" = c(20301, 20302, 20303, 20399, 20401, 20402, 20499, 20501, 20502, 20599, 20681, 20699, 20701, 20799, 20801, 20899),
#   "Household Management" = c(20901, 20902, 20903, 20905, 20999, 29999, 80101, 80102, 80199, 80201, 80202, 80203, 80299, 80301, 80302, 80399, 80601, 80699, 100102),
#   "Shopping" = c(70101, 70102, 70103, 70104, 70105, 70199, 70201, 70299, 70301, 70399, 79999, 160104),
#   "Obtaining Services" = c(80701, 80702, 80799, 90101, 90102, 90103, 90104, 90199, 90201, 90202, 90299, 90301, 90302, 90399, 90401, 90402, 90499, 90501, 90599, 99999, 160105, 160106, 160107),
#   "Travel for Household Activity" = c(180280, 180701, 180782, 180802, 180803, 180806, 180807, 180899, 180901, 180902, 180903, 180904, 180905, 180999, 181081),
#   "Caring for Household Children" = c(30101:30105, 30108:30112, 30186, 30199, 30201:30204, 30299, 30301:30303, 30399),
#   "Caring for Household Adults" = c(30401:30405, 30499, 30501:30504, 30599, 39999),
#   "Travel for Household Members" = c(180381, 180382, 180399, 180801)
# )

## Work and Studies
work_and_related_activities <- c(050101, 050102, 050103, 050189, 050201, 050202, 050203, 050204, 050289, 050301, 050302, 050303, 050304, 050389, 050403, 050404, 050405, 050481, 050499, 059999)
edu_and_related_activities <- c(060101, 060102, 060103, 060104, 060199, 060201, 060202, 060203, 060289, 060301, 060302, 060303, 060399, 060401, 060402, 060403, 060499, 069999)
work_travel <- c(180501, 180502, 180589)
edu_travel <- c(180601, 180682, 180699)

act <- list(
  "Inside Housework" = c(20101, 20102, 20103, 20104, 20199, 20201, 20202, 20203, 20299),
  "Maintenance" = c(20301, 20302, 20303, 20399, 20401, 20402, 20499, 20501, 20502, 20599, 20681, 20699, 20701, 20799, 20801, 20899),
  "Errands" = c(180280, 180701, 180782, 180802, 180803, 180806, 180807, 180899, 180901, 180902, 180903, 180904, 180905, 180999, 181081, 80701, 80702, 80799, 90101, 90102, 90103, 90104, 90199, 90201, 90202, 90299, 90301, 90302, 90399, 90401, 90402, 90499, 90501, 90599, 99999, 160105, 160106, 160107, 20901, 20902, 20903, 20905, 20999, 29999, 80101, 80102, 80199, 80201, 80202, 80203, 80299, 80301, 80302, 80399, 80601, 80699, 100102, 70101, 70102, 70103, 70104, 70105, 70199, 70201, 70299, 70301, 70399, 79999, 160104),
  "Childcare" = c(30101:30105, 30108:30112, 30186, 30199, 30201:30204, 30299, 30301:30303, 30399, 180381, 180801),
  "Adultcare" = c(30401:30405, 30499, 30501:30504, 30599, 39999, 180382, 180399),
  "Work and Studies" = c(work_and_related_activities, edu_and_related_activities, work_travel, edu_travel)
)

# ATUS pet-related activity and travel codes (drop the 807** and 18**** codes if you think they are not as a strong indicator, they are vet visits and travel related stuff)
pet_codes <- c(20601, 20602, 20681, 20699, 80701, 80702, 180280, 180806, 180807)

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

## EDIT: generate pet indicator based on 
## NOTE: This might be highly inaccurate since this predicts 75% of HH does NOT have pets
## the opposite is true btw.
has_pets <- activities |>
  group_by(hhid) |>
  summarize(has_pet = sum(has_pet)) |>
  mutate(has_pet = ifelse(has_pet > 0, 1, 0))

  
## Clean RESPONDENT
personal <- respondent |>
  transmute(
    hhid = TUCASEID,
    id   = TULINENO,
    year = TUYEAR,
    employed    = TELFS < 3,
    labor_force = TELFS < 5,
    in_school   = TESCHENR == 1,
    retired     = TUABSOT == 3,
    disabled    = TUABSOT == 4,
    part_time   = ifelse(employed, TRDPFTPT == 2, 0),
    hours       = ifelse(employed, TEERNHRO, 0),
    hours       = ifelse(hours < 0 | !part_time, 40, hours),
    weight      = ifelse(year == 2020, TU20FWGT, TUFNWGTP)
  ) |>
  transmute(
    hhid, id, year, weight, in_school,
    status = case_when(
      employed & part_time ~ "part-time",
      employed ~ "full-time",
      labor_force ~ "unemployed",
      disabled ~ "disabled",
      retired  ~ "retired",
      .default = "not active"
    )
  )

characteristics <- filter(rosters, id == 1) |>
  select(hhid, age, sex)

## Combine
atus <- activities |>
  group_by(hhid, category) |>
  summarize(total = sum(minutes) / 60 * 7) |>             # minutes measured by day, divided by 60 to get hours, multiplied by 7 for week
  pivot_wider(names_from = "category", values_from = "total", values_fill = 0) |>
  pivot_longer(cols = -hhid, names_to = "category", values_to = "hours") |>
  left_join(hhs, by = "hhid") |>
  left_join(select(personal, -id), by = "hhid") |>
  left_join(characteristics, by = "hhid") |>
  left_join(has_pets, by='hhid') ## EDIT: join pets indicator here!

atus$status <- factor(
  atus$status,
  levels = c("not active", "unemployed", "part-time", "full-time", "disabled", "retired")
)
atus$n_other <- ifelse (atus$n_other < 0, 0, atus$n_other)

atus$active  <- as.numeric(atus$status %in% c("full-time", "part-time", "unemployed"))
atus$married <- as.numeric(atus$married)

save(atus, file = paste0(path, "atus.rda"))

## Weekly Time Use Regression Estimates
atus_reg <- bind_rows(lapply(unique(atus$category), function(ct){
  sub <- filter(atus, category == ct)
  bind_rows(lapply(c("all", "male", "female"), function(sx){
    subb <- if (sx == "all") sub else filter(sub, sex == sx)
    reg  <- glm(hours ~ age + I(age^2) + married + n_other + n_child * youngest + in_school + status, data = subb, family = quasipoisson(), weights = subb$weight)
    cof  <- summary(reg)$coefficients
    data.frame(
      category = ct, sex = sx,
      coefficient = c("Intercept", "Age", "Age2", "Married", "Number - Others", "Number - Minors", "Age of Youngest Minor", "In School", "Unemployed", "Part-Time", "Full-Time", "Disabled", "Retired", "Number Minors * Age Youngest"),
      estimate = cof[,1],
      se       = cof[,2],
      t        = cof[,3],
      p        = cof[,4]
    )
  }))
}))
row.names(atus_reg) <- NULL
attr(atus_reg, "reg_type") <- "poisson"
attr(atus_reg, "status")   <- levels(atus$status)
attr(atus_reg, "logical")  <- c("Married", "In School")
save(atus_reg, file = paste0(path, "atus_reg.rda"))

## Time Use Regression, Active, Separate by have Children [Series of Named Lists]
categories <- unique(atus$category)
sexes      <- c("all", "male", "female")
children   <- c("all", "child", "none")
atus_reg_active <- lapply(categories, function(ct){
  sub   <- filter(atus, category == ct)
  reg_sex <- lapply(sexes, function(sx){
    subb <- if (sx == "all") sub else filter(sub, sex == sx)
    reg_child <- lapply(children, function(chd){
      if (chd == "none"){
        subbb <- filter(subb, n_child == 0)
        reg   <- glm(hours ~ age + I(age^2) + active + married, data = subbb, family = quasipoisson(), weights = subbb$weight)
      } else {
        subbb <- if (chd == "all") subb else filter(subb, n_child > 0)
        reg   <- glm(hours ~ age + I(age^2) + active + married + n_child * youngest, data = subbb, family = quasipoisson(), weights = subbb$weight)
      }
      summ_reg <- summary(reg)[c("coefficients", "df", "dispersion", "null.deviance", "deviance")]
      summ_reg$R2 <- 1 - summ_reg$deviance / summ_reg$null.deviance
      return(summ_reg)
    })
    names(reg_child) <- children
    return(reg_child)
  })
  names(reg_sex) <- sexes
  return(reg_sex)
})
names(atus_reg_active) <- categories
attr(atus_reg_active, "reg_type") <- "quasi-poisson"
attr(atus_reg_active, "list_hierarchy") <- list(Categories = categories, Sex = sexes, Children = children)
save(atus_reg_active, file = paste0(path, "atus_reg_active.rda"))

## Probability Living with Child
with_child <- rosters |>
  mutate(
    is_grand = relation == "grandparent",
    is_child = relation == "child"
  ) |>
  group_by(hhid) |>
  summarize(grandparent = sum(is_grand), children = sum(is_child)) |>
  mutate(grandparent = grandparent > 0, children = children > 0) |>
  right_join(rosters, by = "hhid") |>
  mutate(
    with_parent = case_when(
      relation == "parent" & grandparent ~ 1,
      relation == "child" ~ 1,
      .default = 0
    )
  ) |>
  filter(age >= 18 & age <= 80) |>
  select(hhid, age, sex, with_parent) |>
  left_join(select(personal, hhid, weight), by = "hhid") |>
  select(-hhid)

reg_parent <- glm(with_parent ~ sex + age + I(age^2) + I(age^3), data = with_child, family = binomial(link = "logit"))
summary(reg_parent)
cof_parent <- summary(reg_parent)$coefficients

parent_reg <- data.frame(
  coefficient = c("Intercept", "Male", "Age", "Age2", "Age3"),
  estimate = cof_parent[,1],
  se       = cof_parent[,2],
  t        = cof_parent[,3],
  p        = cof_parent[,4]
)
row.names(parent_reg) <- NULL
attr(parent_reg, "reg_type") <- "logit"
save(parent_reg, file = paste0(path, "parent_reg.rda"))


## Expected Number of Others Living with Person
others_reg <- bind_rows(lapply(c("all", "male", "female"), function(sx){
  sub <- if (sx == "all") atus else filter(atus, sex == sx)
  sub <- select(sub, -hhid, -category, -hours, -year, -sex) |>
    distinct()
  reg  <- glm(n_other ~ age + I(age^2) + married + n_child * youngest + in_school + status, data = sub, family = quasipoisson(), weights = sub$weight)
  cof  <- summary(reg)$coefficients
  data.frame(
    sex = sx,
    coefficient = c("Intercept", "Age", "Age2", "Married", "Number - Minors", "Age of Youngest Minor", "In School", "Unemployed", "Part-Time", "Full-Time", "Disabled", "Retired", "Number Minors * Age Youngest"),
    estimate = cof[,1],
    se       = cof[,2],
    t        = cof[,3],
    p        = cof[,4]
  )
}))
row.names(others_reg) <- NULL
attr(others_reg, "reg_type") <- "poisson"
attr(others_reg, "status")   <- levels(atus$status)
attr(others_reg, "logical")  <- c("Married", "In School")
save(others_reg, file = paste0(path, "others_reg.rda"))

### Predicted Number of Others goes down with age, so likely best to just use previous information and project forward rather than use expected value ...
