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
