## ================================================
## Estimation of Parameters
## Saves the fitted models to Regression/qp_regressions.rds;
## the LaTeX tables are built from it by 01b_regression_tables_tex.R
## ================================================

## Load Libraries

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr
)

## Load ATUS Data
## load("/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/atus.rda")
load("Data/atus.rda")

## =============================================================================
## PAPER PARAMETERS & TABLES
## =============================================================================

## different demographics 
demographics <- c("male - no children", 
                  "female - no children", 
                  "total - no children",
                  "male - with children", 
                  "female - with children", 
                  "total - with children")

## Regression Specification function
regression_spec <- function(dt, demographic){
  
  head(dt)
  
  if (grepl("with children", demographic)) {
    fit   <- glm(hours ~ age + I(age^2) + work_and_studies_hours + has_pet + homeowner + spouse_status + status + n_child + youngest, data = dt, weights = dt$weight, family = quasipoisson("log"))
  } else {
    fit   <- glm(hours ~ age + I(age^2) + work_and_studies_hours + has_pet + homeowner + spouse_status + status, data = dt, weights = dt$weight, family = quasipoisson("log"))
  }
  
  ## Extract Tweedie variance parameters - phi and p [Var(Hours|mu) = phi * mu^p]
  ## just using the variance of individual residuals is too noisy
  ## so cut them into groups and estimate the mean across groups
  mu      <- fitted(fit)
  r_mu    <- rank(mu, ties.method = "first")
  n_bins  <- min(100, length(r_mu))
  g       <- cut(r_mu, breaks = quantile(r_mu, probs = seq(0, 1, length.out = n_bins + 1)), include.lowest = TRUE)
  mb      <- tapply(mu, g, mean)
  vb      <- tapply((dt$hours - mu)^2, g, mean)
  ok      <- is.finite(mb) & is.finite(vb) & vb > 0 & mb > 0
  vfit    <- lm(log(vb[ok]) ~ log(mb[ok]))
  fit$p   <- unname(coef(vfit)[2])
  fit$phi <- exp(unname(coef(vfit)[1]))
  fit$hid <- dt$hhid                                     # to align correlation matrix with rows
  fit$pr  <- (dt$hours - mu) / sqrt(fit$phi * mu^fit$p)
  
  return(fit)
}

## Estimate the models (one per time-use category) for a demographic subset
estimate_by_demographic <- function(demographic) {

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
  
  ## Perform Regressions across different categories
  fitK <- lapply(categories, function(ctg) {
    ## filter out the different time use categories
    dt <- if (ctg == "Total"){
      subdat |>
        group_by(hhid) |>
        summarize(hours = sum(hours)) |>
        left_join( filter(subdat, category == categories[1]) |> select(-hours), by = "hhid" )
    } else { filter(subdat, category == ctg) }
    
    return(dt)
    
    }) |> 
    lapply(regression_spec, demographic = demographic) |>
    setNames(categories)
  
  return(fitK)
  
}

## apply above function to all demographics categories
fitRegression <- sapply(demographics, estimate_by_demographic, simplify = FALSE)

dir.create("Regression", showWarnings = FALSE)
saveRDS(fitRegression, file = "Regression/qp_regressions.rds")
