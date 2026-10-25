
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tweedie, 
  statmod,
  dplyr
)

setwd("/home/rstudio/atus")
load("Data/atus.rda")

regression_spec <- function(dt) {
  fml <- hours ~ age + I(age^2) + married + work_and_studies_hours + has_pet + homeowner
  
  # Profile likelihood over candidate values of p strictly between 1 and 2
  tp <- tweedie_profile(
    formula = fml,
    data = dt,
    weights = dt$weight,
    p.vec = seq(1.05, 1.95, by = 0.05),
    do.plot = FALSE,
    link.power = 0 # 0 denotes log-link
  )
  
  best_p <- tp$p.max
  
  print(best_p)
  
  # Fit standard GLM conditioned on the estimated MLE of p
  fit <- glm(
    fml,
    data = dt,
    weights = dt$weight,
    family = tweedie(var.power = best_p, link.power = 0)
  )
  
  # 3. Extract parameters
  mu      <- fitted(fit)
  fit$p   <- best_p
  # Pearson dispersion estimate: sum(w * (y - mu)^2 / mu^p) / df.residual
  fit$phi <- summary(fit)$dispersion
  fit$hid <- dt$hhid
  fit$pr  <- (dt$hours - mu) / sqrt(fit$phi * (mu^fit$p))
  
  return(fit)
}

demographic <- "male - with children"

atus_by_demographics <- list(
  "male - no children"     = filter(atus, sex == "male" & n_child == 0),
  "female - no children"   = filter(atus, sex == "female" & n_child == 0),
  "total - no children"    = filter(atus, n_child == 0),
  "male - with children"   = filter(atus, sex == "male" & n_child > 0),
  "female - with children" = filter(atus, sex == "female" & n_child > 0),
  "total - with children"  = filter(atus, n_child > 0)
)

## generate subdat based on the above list
subdat   <- atus_by_demographics[[demographic]]

## Remove childcare category for demographics without children
if (grepl("no children", demographic)) {
  categories <- unique(atus$category) |>
    grep("Childcare", x = _, value = TRUE, invert = TRUE) |>
    c("Total")
} else {
  categories <- c(unique(atus$category), "Total")
}

cats <- setdiff(categories, "Total")

ctg <- "Childcare"

dt <- if (ctg == "Total"){
  subdat |>
    group_by(hhid) |>
    summarize(hours = sum(hours)) |>
    left_join( filter(subdat, category == categories[1]) |> select(-hours), by = "hhid" )
} else { filter(subdat, category == ctg) }


regression_spec(dt)

