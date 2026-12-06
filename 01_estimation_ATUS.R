## ================================================
## Estimation of Parameters and Regression Tables
## ================================================

## Load Libraries

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, 
  modelsummary, 
  tinytable, 
  pandoc
)

## Load ATUS Data
## load("/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/atus.rda")
setwd("/home/rstudio/atus")
load("Data/atus.rda")

reg_table_path <- "RegressionTables/"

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
    fit   <- glm(hours ~ age + I(age^2) + work_and_studies_hours + has_pet + homeowner + spouse_status + n_child + youngest, data = dt, weights = dt$weight, family = quasipoisson("log"))
  } else {
    fit   <- glm(hours ~ age + I(age^2) + work_and_studies_hours + has_pet + homeowner + spouse_status, data = dt, weights = dt$weight, family = quasipoisson("log"))
  }
  
  ## Extract Tweedie variance parameters - phi and p [Var(Hours|mu) = phi * mu^p]
  ## just using the variance of individual residuals is too noisy
  ## so cut them into groups and estimate the mean across groups
  mu      <- fitted(fit)
  r_mu    <- rank(mu, ties.method = "first")
  n_bins  <- min(100, length(r_mu))
  g       <- cut(r_mu, breaks = quantile(r_mu, probs = seq(0, 1, length.out = n_bins + 1)), include.lowest = TRUE)
  #mu      <- fitted(fit)
  #g       <- cut( rank(mu, ties.method = "first"), breaks = quantile(rank(mu), probs = seq(0,1, length.out = 101)), include.lowest = TRUE)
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

## Generate regression/variance/corr tables given demographic subset
generate_tables_by_demographics <- function(demographic) {

  dir.create(reg_table_path)
  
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
  
  ## save into docx table
  modelsummary(
    fitK, 
    stars = TRUE, 
    fmt=5, 
    output=paste0(reg_table_path, demographic, " A regression", ".docx"), 
    title = paste("Demographics:" , demographic), overwrite = T)
  
  ## Extract Coefficients           [to be included in paper]
  Betas <- t(sapply(fitK, coef))
  
  ## Extract Variance function parameters     [to be included in paper]
  Vars  <- data.frame(
    category = categories,
    phi      = sapply(fitK, `[[`, "phi"),
    p        = sapply(fitK, `[[`, "p"),
    row.names = NULL
  )
  
  ## variance table
  tt(Vars, caption = paste0("Variance parameter estimates for ", demographic)) |> 
    save_tt(paste0(reg_table_path, demographic, " B variance", ".docx"), overwrite = T)
  
  ## Extract Pearson-residual correlation matrix (categories only; align by hhid)  [to be included in paper]
  ord <- fitK[[categories[1]]]$hid
  PR  <- sapply(cats, function(ctg) fitK[[ctg]]$pr[match(ord, fitK[[ctg]]$hid)])
  if (anyNA(PR)) stop("Missing values found in residual matrix")
  Rcorr <- cor(PR)
  
  ## correlation table
  tt(as.data.frame(Rcorr), caption = paste0("Pearson-residual correlation matrix for ", demographic)) |>
    save_tt(paste0(reg_table_path, demographic, " C correlation", ".docx"), overwrite = T)
  
  return(fitK)
  
}

## apply above function to all demographics categories
fitRegression <- sapply(demographics, generate_tables_by_demographics)

saveRDS(fitRegression, file = "Regression/qp_regressions.rds")

output_file <- paste0(reg_table_path, "combined_output.docx")

doc_files <- list.files(path = reg_table_path, pattern = "^[^~].*\\.docx$", full.names = TRUE)
doc_files <- sort(doc_files)
doc_files <- normalizePath(doc_files[doc_files != output_file], winslash = "/", mustWork = FALSE)

## concatenate the documents into a combined_output
system2("pandoc", args = c(shQuote(doc_files), "-o", output_file))

