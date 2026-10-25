## =============================================================================
## HHS RELIABILITY TEST - PROOF OF CONCEPT
## -----------------------------------------------------------------------------
##
## =============================================================================

## Load Libraries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  dplyr, 
  modelsummary, 
  tinytable, 
  pandoc
)

## TODO: decimal places
## TODO: flextable
## TODO: Look into weights in ATUS. Look into days. Look into 

## Load ATUS Data
## load("/Users/chris/Dropbox/Chris/Forensic Economics/data/ATUS 2003-2024/atus.rda")
setwd("/home/rstudio/atus")
load("Data/atus.rda")

## =============================================================================
## PAPER PARAMETERS & TABLES
## =============================================================================

## EDIT: Changes here
demographics <- c("male - no children", "female - no children", "total - no children",
                  "male - with children", "female - with children", "total - with children")

reg_table_path <- "RegressionTables/"
dir.create(reg_table_path)

regression_spec <- function(dt){
  
  fit   <- glm(hours ~ age + I(age^2) + married + work_and_studies_hours + has_pet + homeowner, data = dt, weights = dt$weight, family = quasipoisson("log"))
  
  ## Extract Tweedie variance parameters - phi and p [Var(Hours|mu) = phi * mu^p]
  ## just using the variance of individual residuals is too noisy
  ## so cut them into groups and estimate the mean across groups
  mu      <- fitted(fit)
  g       <- cut( rank(mu, ties.method = "first"), breaks = quantile(rank(mu), probs = seq(0,1, length.out = 101)), include.lowest = TRUE)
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
    lapply(regression_spec) |>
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

# =============================================================================
## RELIABILITY TEST
## =============================================================================

## Create General Functions
create_prior <- function(person){
  # person - data.frame of individual characteristics for prediction
  mu  <- setNames(sapply(fitK, predict, newdata = person, type = "response"), Vars$category)
  CV2 <- setNames(Vars$phi, Vars$category) * mu^(setNames(Vars$p, Vars$category) - 2)
  sg2 <- log(1 + CV2)
  Sig <- diag(sqrt(sg2[cats])) %*% Rcorr %*% diag(sqrt(sg2[cats]))

  # ensure Sig positive definition  [insurance - likely not needed]
  eig <- eigen(Sig, symmetric = TRUE)
  Sig <- eig$vectors %*% diag(pmax(eig$values, 1e-8), nrow(Sig)) %*% t(eig$vectors)

  # note - mu: mean hours, m: standardized mean of log hours
  list(
    mu_cat   = mu[cats],
    mu_total = mu["Total"],
    m_cat    = log(mu[cats]) - sg2[cats]/2,
    m_total  = unname(log(mu["Total"]) - sg2["Total"]/2),
    Sigma    = Sig,
    s_total  = unname(sqrt(sg2["Total"]))
  )
}

estimate_reliability <- function(report, prior, other_hours = 40 + (6+2)*7, ref = "Inside Housework"){
  # report - named vector of reported hours for each category
  r     <- report[cats]    # to ensure same order
  r_tot <- sum(r)

  # Feasibility test  (other_hours = sleep, work, eating, other personal)
  feasible <- ( (24 * 7) - r_tot - other_hours ) >= 0

  # Level test
  z_tot <- (log(r_tot) - prior$m_total) / prior$s_total
  p_z   <- pnorm(z_tot, lower.tail = FALSE)

  # Composition test
  col_ref <- which(cats == ref)   # using one category as reference for ratios & this one makes the most sense due to being ubiquitous
  obs     <- which(r > 0)
  if (!(col_ref %in% obs)) stop(paste0("Reported 0 hours in ", ref, ". Choose a different reference category."))
  free    <- setdiff(obs, col_ref)
  psi     <- log(r[free]) - log(r[col_ref])                      # observed coordinates as log-ratios against reference
  A <- matrix(0, length(free), length(cats))                  # contrast matrix - converts category-space to log-ratio space
  for (i in seq_along(free)){
    A[i, free[i]] <- 1
    A[i, col_ref]    <- -1
  }
  m_psi <- as.vector(A %*% prior$m_cat)                       # predictive mean of coordinates
  s_psi <- A %*% prior$Sigma %*% t(A)                         # predictive covariance of coordinates
  # make s_psi positive, definite
  eig   <- eigen(s_psi, symmetric = TRUE)
  s_psi <- eig$vectors %*% diag(pmax(eig$values, 1e-8), nrow(s_psi)) %*% t(eig$vectors)
  # Mahalanobis distance matrix between claimant's mix and typical mix (how many standard devaitions away is whole compositions, accounting for correlations)
  Q     <- as.numeric( t(psi - m_psi) %*% solve(s_psi) %*% (psi - m_psi) )

  # Most anomalous category
  z_std <- (psi - m_psi) / sqrt(diag(s_psi))
  z_max <- max(abs(z_std))

  # Overall Statistic
  Q_overall <- z_tot^2 + Q

  # Return statistics
  list(
    hours_tot = r_tot,
    feasible  = feasible,
    z_total   = z_tot,
    p_level   = p_z,
    Q         = Q,
    df_comp   = length(free),
    p_comp    = pchisq(Q, length(free), lower.tail = FALSE),
    z_max     = z_max,
    p_max     = 1 - (2 * pnorm(z_max) - 1)^length(free),
    Q_overall = Q_overall,
    p_overall = pchisq(Q_overall, length(cats), lower.tail = FALSE)
  )
}

## =============================================================================
## Examples
## =============================================================================

## NOTE: I did not change this to the 4-5 categories
claimant <- data.frame(age = 40, married = 1, status = "full-time")
prior    <- create_prior(claimant)

report1   <- setNames(c(7, 8, 4, 1, 3), cats)
score1    <- estimate_reliability(report1, prior)
score1

report2   <- setNames(c(3, 18, 4, 1, 3, 0, 0, 10, 0), cats)
score2    <- estimate_reliability(report2, prior)
score2

report3   <- setNames(c(10, 18, 4, 1, 22, 0, 0, 10, 5), cats)
score3    <- estimate_reliability(report3, prior)
score3

report4   <- setNames(c(10, 35, 10, 1, 22, 15, 0, 10, 5), cats)
score4    <- estimate_reliability(report4, prior)
score4
