## ========================================
## DVD vs. Estimation Validation
## ========================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse
)

dvd_benchmarks <- read_csv("./Regression/DVD_Estimates.csv")

cat_names <- c("Inside Housework", "Maintenance", "Errands", "Childcare", "Adultcare")

# Reshape benchmarks to long format first (each category becomes its own row)
dvd_benchmarks <- dvd_benchmarks %>%
  pivot_longer(
    cols = c(all_of(cat_names)),
    names_to = "category",
    values_to = "dvd_hours"
  ) %>%
  # Drop Childcare rows for "no children" demographic groups
  filter(!(child_status == "no_children" & category == "Childcare")) |>
  mutate(
    model_demographic = case_when(
      sex == "male" & child_status == "no_children" ~ "male - no children",
      sex == "male" & child_status != "no_children" ~ "male - with children",
      sex == "female" & child_status == "no_children" ~ "female - no children",
      sex == "female" & child_status != "no_children" ~ "female - with children",
      .unmatched = "error"
    )
  )

# Load saved regression models
model <- readRDS("./Regression/qp_regressions.rds")

dvd_predictions <- dvd_benchmarks |>
  
  mutate(
    married                = as.numeric(marital == "married"),
    work_and_studies_hours = `Work and Studies`,
    
    age = if ("age" %in% names(pick(everything()))) age else case_when(
      age_group == "under_45" ~ 32,
      age_group == "45_54"    ~ 49.5,
      age_group == "55_plus"  ~ 65,
      age_group == "under_62" ~ 55,
      age_group == "62_74"    ~ 68,
      age_group == "75_plus"  ~ 80,
      TRUE                    ~ 42   
    ),
    has_pet   = .25,
    homeowner = .73,
  ) |>
  # 2. Row-wise prediction looking up model[[model_demographic]][[category]]
  rowwise() |>
  mutate(
    pred_hours = {
      mod <- model[[model_demographic]][[category]]
      as.numeric(
        predict(
          mod,
          newdata = tibble(
            age                    = age,
            married                = married,
            work_and_studies_hours = work_and_studies_hours,
            has_pet                = has_pet,
            homeowner              = homeowner
          ),
          type = "response"
        )
      )
    }
  ) |>
  ungroup() |>
  mutate(
    err = dvd_hours - pred_hours,
    sqr_err = (dvd_hours - pred_hours)^2
  )

ggplot(data=dvd_predictions, aes(x=model_demographic, y=err)) +
  geom_boxplot() +
  facet_wrap(~category) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(data=dvd_predictions, aes(x=as.factor(age), y=err)) +
  geom_boxplot() +
  facet_wrap(~category) 

