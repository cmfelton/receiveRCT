## NOTE: Various versions of ChatGPT assisted with writing code for this project.

library(tidyverse)
library(here)
library(dfadjust)

#' @param treat treatment indicator vector taking on vals 0, 1
#' @param outcome outcome vector
#' @param inf indicator for whether CIs should be constructed
#' @param conf_level desired confidence level, default 0.95
#' 
#' Returns the diff-in-means estimate of the ITT with CIs
#' constructed using Neyman's conservative variance estimator.
get_dim_neyman <- function(treat,
                           outcome,
                           inf = TRUE,
                           conf_level = 0.95) {
  
  if (length(treat) != length(outcome)) {
    stop("Treatment and outcome vectors must be the same length.")
  }
  
  if (is.numeric(treat) == FALSE) {
    stop("Treatment vector must be numeric.")
  }
  
  if (is.numeric(outcome) == FALSE) {
    stop("Outcome vector must be numeric.")
  }
  
  n_obs <- length(treat)
  n_treat <- sum(treat == 1)
  n_control <- n_obs - n_treat
  
  y1_vec <- outcome[treat == 1]
  y0_vec <- outcome[treat == 0]
  
  dim_est <- mean(y1_vec) - mean(y0_vec)
  
  if (inf == TRUE) {
    
    y1_term <- var(y1_vec) / n_treat
    y0_term <- var(y0_vec) / n_control
    
    neyman_var <- y1_term + y0_term
    
    alpha <- 1 - conf_level
    
    z_score <- qnorm(p = 1 - (alpha/2))
    
    ci_upper <- dim_est + (z_score*sqrt(neyman_var))
    ci_lower <- dim_est - (z_score*sqrt(neyman_var))
    
    out <- list(dim_est = dim_est,
                ci_upper = ci_upper,
                ci_lower = ci_lower,
                var_est = neyman_var)
    
    return(out)
    
  } else {
    
    return(dim_est)
    
  }
  
}

#' @param treat treatment indicator vector taking on vals 0, 1
#' @param outcome outcome vector
#' @param covariates matrix of covariates
#' @param inf indicator for whether CIs should be constructed
#' @param conf_level desired confidence level, default 0.95
#' 
#' Returns estimated ITT using Lin's fully saturated regression
#' specification with CIs constructed from robust standard error 
#' estimates using Bell and McCaffrey's df correction. Mean 
#' imputation is used for missing pre-treatment covariates. When
#' all covariates are missing, these observations only contribute
#' through the diff in means, since all covariates are demeaned and
#' interacted with the treatment.
#' 
#' Lin's paper: https://www.jstor.org/stable/23566512
#' 
#' Bell and McCaffrey: https://www150.statcan.gc.ca/n1/pub/12-001-x/2002002/article/9058-eng.pdf
get_lin_est <- function(outcome,
                        treat,
                        covariates,
                        inf = TRUE,
                        conf_level = 0.95) {
  
  if (length(treat) != length(outcome)) {
    stop("Treatment and outcome vectors must be the same length.")
  }
  
  if (is.numeric(treat) == FALSE) {
    stop("Treatment vector must be numeric.")
  }
  
  if (is.numeric(outcome) == FALSE) {
    stop("Outcome vector must be numeric.")
  }
  
  # demeaning covariates
  covariates <- scale(covariates, scale = FALSE)
  
  covariates[is.na(covariates)] <- 0
  
  # running Lin's regression
  lin_fit <- lm(outcome ~ treat*covariates)
  ITT_est <- unname(lin_fit$coefficients["treat"])
  
  # getting Bell and McCaffrey df-adjusted HC2 SE
  adj_SE <- dfadjustSE(lin_fit, ell = 2)[[2]][4]
  
  # calculating confidence intervals
  alpha <- 1 - conf_level
  
  ITT_upper <- ITT_est + qnorm(1 - (alpha/2))*adj_SE
  ITT_lower <- ITT_est - qnorm(1 - (alpha/2))*adj_SE
  
  h <- hatvalues(lin_fit)
    
  n_obs <- nobs(lin_fit)
  p_fit <- lin_fit$rank
  mean_leverage <- mean(h)
  max_leverage <- max(h)
  sd_leverage <- sd(h)
  
  out <- list(ITT_est = ITT_est,
              ITT_upper = ITT_upper,
              ITT_lower = ITT_lower,
              adj_SE = adj_SE,
              n_obs = n_obs,
              p_fit = p_fit,
              mean_leverage = mean_leverage,
              max_leverage = max_leverage,
              sd_leverage = sd_leverage)
  
  return(out)
  
}

#' @param dat data.frame
#' @param outcome name of outcome variable in dat as a string
#' @param treat name of treatment variable in dat as a string; variable must take on 0,1, and NA only
#' @param conf_level confidence level, default 95%
#' @param bonf whether to report bonferroni-corrected CIs, default true
#' @param n_hypotheses number of hypotheses
#' @param specification model specification for regression adjustment
get_ITT_results <- function(dat,
                            outcome,
                            treat,
                            conf_level = 0.95,
                            bonf = TRUE,
                            n_hypotheses = 10,
                            specification = NULL) {
  
  if (bonf == TRUE) {
    
    alpha <- 1 - conf_level
    alpha <- alpha / n_hypotheses
    conf_level <- 1 - alpha
    
  }
  
  for_dim <- dat %>%
    dplyr::select(!!sym(treat), !!sym(outcome), T2_missing) %>%
    filter(T2_missing == 0)
  
  outcome_vec <- for_dim %>%
    dplyr::select(!!sym(outcome)) %>%
    unlist()
  
  treat_vec <- for_dim %>%
    dplyr::select(!!sym(treat)) %>%
    unlist()
  
  dim_res <- get_dim_neyman(treat = treat_vec,
                            outcome = outcome_vec,
                            inf = TRUE,
                            conf_level = conf_level)
  
  if (specification == "full") {
    
    for_lin <- dat %>%
      dplyr::select(!!sym(treat), !!sym(outcome), T1_missing, T2_missing,
                    Sex_1, Education_3, Education_4, Marital_stat_1,
                    Marital_stat_2, Marital_stat_3, Ethnicity_1, Ethnicity_2, Ethnicity_3,
                    Age, pro_dummy, Severity, T1_service_attend, T1_private_pray, T1_read_bible,
                    T1_repent_index_std, T1_abs_index_std, T1_compassion_index_std, T1_benev_index_std,
                    T1_comm_index_std, T1_DS_index_rv_std, T1_anxiety_index_rv_std, 
                    T1_depress_index_rv_std, T1_trauma_index_rv_std, T1_flourish_index_std) %>%
      filter(T2_missing == 0) %>%
      dplyr::select(-c(T1_missing, T2_missing))
    
  } else if (specification == "demorelbase") {
    
    baseline_outcome <- str_replace(outcome, "T2_", "T1_")
    
    for_lin <- dat %>%
      dplyr::select(!!sym(treat), !!sym(outcome), T1_missing, T2_missing,
                    Sex_1, Education_3, Education_4, Marital_stat_1,
                    Marital_stat_2, Marital_stat_3, Ethnicity_1, Ethnicity_2, Ethnicity_3,
                    Age, pro_dummy, Severity, T1_service_attend, T1_private_pray, T1_read_bible,
                    !!sym(baseline_outcome)) %>%
      filter(T2_missing == 0) %>%
      dplyr::select(-c(T1_missing, T2_missing))
    
  } else if (specification == "demobase") {
    
    baseline_outcome <- str_replace(outcome, "T2_", "T1_")
    
    for_lin <- dat %>%
      dplyr::select(!!sym(treat), !!sym(outcome), T1_missing, T2_missing,
                    Sex_1, Education_3, Education_4, Marital_stat_1,
                    Marital_stat_2, Marital_stat_3, Ethnicity_1, Ethnicity_2, Ethnicity_3,
                    Age, !!sym(baseline_outcome)) %>%
      filter(T2_missing == 0) %>%
      dplyr::select(-c(T1_missing, T2_missing))
    
  } else if (specification == "relbase") {
    
    baseline_outcome <- str_replace(outcome, "T2_", "T1_")
    
    for_lin <- dat %>%
      dplyr::select(!!sym(treat), !!sym(outcome), T1_missing, T2_missing,
                    pro_dummy, Severity, T1_service_attend, T1_private_pray, 
                    T1_read_bible, !!sym(baseline_outcome)) %>%
      filter(T2_missing == 0) %>%
      dplyr::select(-c(T1_missing, T2_missing))
    
  } else if (specification == "baseonly") {
    
    baseline_outcome <- str_replace(outcome, "T2_", "T1_")
    
    for_lin <- dat %>%
      dplyr::select(!!sym(treat), !!sym(outcome), !!sym(baseline_outcome),
                    T1_missing, T2_missing,) %>%
      filter(T2_missing == 0) %>%
      dplyr::select(-c(T1_missing, T2_missing))
    
  }
  
  outcome_vec <- for_lin %>%
    dplyr::select(!!sym(outcome)) %>%
    unlist()
  
  treat_vec <- for_lin %>%
    dplyr::select(!!sym(treat)) %>%
    unlist()
  
  covariates <- for_lin %>%
    dplyr::select(-any_of(c(treat, outcome))) %>% 
    as.matrix()
  
  lin_res <- get_lin_est(outcome = outcome_vec,
                         treat = treat_vec,
                         covariates = covariates,
                         inf = TRUE,
                         conf_level = conf_level)
  
  res_df <- data.frame(
    outcome = c(outcome, 
                outcome),
    estimator = c("DiM", 
                  "Lin"),
    estimate = c(dim_res$dim_est,
                 lin_res$ITT_est),
    ci_upper = c(dim_res$ci_upper,
                 lin_res$ITT_upper),
    ci_lower = c(dim_res$ci_lower,
                 lin_res$ITT_lower),
    bonferroni = c(as.numeric(bonf),
                   as.numeric(bonf)),
    estimated_SE = c(NA, 
                     lin_res$adj_SE),
    n_obs = c(NA, 
              lin_res$n_obs),
    p_fit = c(NA, 
              lin_res$p_fit),
    mean_leverage = c(NA, 
                      lin_res$mean_leverage),
    max_leverage = c(NA, 
                     lin_res$max_leverage),
    sd_leverage = c(NA, 
                    lin_res$sd_leverage)
  )
  
  return(res_df)
  
}

#' @param dat data.frame with treatment and outcome variables
#' @param treat string, name of treatment variable
#' @param outcome string, name of outcome variable
get_period_means <- function(dat, treat, outcome) {
  
  t1_name <- paste0("T1_", outcome)
  t2_name <- paste0("T2_", outcome)
  t3_name <- paste0("T3_", outcome)
  
  means_tab <- dat %>%
    group_by(!!sym(treat)) %>%
    summarize(t1_outcome = mean(!!sym(t1_name), na.rm = TRUE),
              t2_outcome = mean(!!sym(t2_name), na.rm = TRUE),
              t3_outcome = mean(!!sym(t3_name), na.rm = TRUE))
  
  return(means_tab)
  
}

#' @param dat data.frame with treatment and outcome variables
#' @param treat string, name of treatment variable
#' @param outcome string, name of outcome variable
get_one_mean_est <- function(dat, treat, outcome) {
  
  t1_name <- paste0("T1_", outcome)
  t2_name <- paste0("T2_", outcome)
  t3_name <- paste0("T3_", outcome)
  
  dat_for_boot <- dat %>%
    dplyr::select(!!sym(treat), !!sym(t1_name), 
                  !!sym(t2_name), !!sym(t3_name))
  
  trt_bs <- dat_for_boot[dat_for_boot$treat == 1,]
  ctr_bs <- dat_for_boot[dat_for_boot$treat == 0,]
  
  trt_bs <- trt_bs[sample(1:nrow(trt_bs), replace = TRUE),]
  ctr_bs <- ctr_bs[sample(1:nrow(ctr_bs), replace = TRUE),]
  
  dat_for_boot <- bind_rows(trt_bs, ctr_bs)
  
  means_tab <- get_period_means(dat = dat_for_boot,
                                treat = treat,
                                outcome = outcome)
  
  return(means_tab)
  
}

#' @param dat data.frame with treatment and outcome variables
#' @param treat string, name of treatment variable
#' @param outcome string, name of outcome variable
#' @param n_boot number of bootstrap samples to draw
get_bootstrap_means <- function(dat, treat, outcome, n_boot) {
  
  res_df <- map(.x = 1:n_boot,
                .f = ~get_one_mean_est(dat, treat, outcome)) %>%
    bind_rows
  
  return(res_df)
  
}

#' @param bs_df data.frame of bootstrap replicates
#' 
#' Returns CI for the mean outcome in a particular period and treatment arm.
get_bs_CI <- function(bs_df) {
  
  trt_df <- bs_df[bs_df$treat == 1,]
  ctr_df <- bs_df[bs_df$treat == 0,]
  
  trt_df <- trt_df %>%
    summarize(across(
      ends_with("outcome"),
      list(upper = ~ quantile(.x, 0.975),
           lower = ~ quantile(.x, 0.025))
    )) %>%
    mutate(treat = 1)
  
  ctr_df <- ctr_df %>%
    summarize(across(
      ends_with("outcome"),
      list(upper = ~ quantile(.x, 0.975),
           lower = ~ quantile(.x, 0.025))
    )) %>%
    mutate(treat = 0)
  
  CI_df <- bind_rows(trt_df, ctr_df)
  
  return(CI_df)
  
}

#' @param outcome outcome vector
#' @param assign_treat treatment assignment vector
#' @param comply compliance indicator
#' @param one_sided indicates whether non-compliance is one-sided
#' 
#' Returns the bounds derived in Aronow, Baron, and Pinson 2019.
#' 
#' Paper: https://doi.org/10.1017/pan.2019.5 
#' 
#' Replication code, from which I borrow heavily: https://doi.org/10.7910/DVN/GXXYMH
get_ITTc_bounds <- function(outcome, assign_treat, comply, one_sided = TRUE) {
  
  fail_to_comply <- 1 - comply
  
  ## prop compliance failures among controls, 0 b/c can't access workbook if control
  if (one_sided == TRUE) {
    
    f0 <- 0
    
  } else {
    
    f0 <- mean(fail_to_comply[assign_treat == 0])
    
  }
  
  ## prop compliance failures among treated
  f1 <- mean(fail_to_comply[assign_treat == 1])
  
  ## trim amounts
  trim0 <- (f1)/(1 - f0)
  trim1 <- (f0)/(1 - f1)
  
  dat <- data.frame(outcome, assign_treat, fail_to_comply)
  dat_sorted <- dat[order(outcome),]
  
  ## creating empirical CDFs
  
  {
    
    out_D0 <- dat_sorted[dat_sorted$fail_to_comply == 0 & dat_sorted$assign_treat == 0,]
    out_D1 <- dat_sorted[dat_sorted$fail_to_comply == 0 & dat_sorted$assign_treat == 1,]
    
    out_D0_CDF <- rep(1/nrow(out_D0), nrow(out_D0))
    out_D1_CDF <- rep(1/nrow(out_D1), nrow(out_D1))
    
    for (i in 2:length(out_D0_CDF)) {out_D0_CDF[i] <- out_D0_CDF[i] + out_D0_CDF[i-1]}
    for (i in 2:length(out_D1_CDF)) {out_D1_CDF[i] <- out_D1_CDF[i] + out_D1_CDF[i-1]}
    
  }
  
  ## getting trimmed means 
  
  Y0_upper <- mean(out_D0$outcome[out_D0_CDF > trim0])
  Y0_lower <- mean(out_D0$outcome[out_D0_CDF < (1 - trim0)])
  
  Y1_upper <- mean(out_D1$outcome[out_D1_CDF > trim1])
  Y1_lower <- mean(out_D1$outcome[out_D1_CDF < (1 - trim1)])
  
  ITTc_lower <- Y1_lower - Y0_upper
  ITTc_upper <- Y1_upper - Y0_lower
  
  return(list(Y0_upper = Y0_upper,
              Y0_lower = Y0_lower,
              Y1_upper = Y1_upper,
              Y1_lower = Y1_lower,
              ITTc_upper = ITTc_upper,
              ITTc_lower = ITTc_lower)) 
  
}

#' @param Cn value at which function is evaluated
#' @param upper_bound estimated upper bound in partially identified set
#' @param lower_bound estimated lower bound in partially identified set
#' @param sigma_UB estimated standard error for the upper bound estimator
#' @param sigma_LB estimated standard error for the lower bound estimator
#' @param alpha tolerable false-positive rate
#' @param n_obs number of observations in the dataset
#' 
#' Function to be minimized w/r/t Cn.
#' Borrows heavily from https://github.com/cran/GJRM/blob/master/R/mb.r.
#Cn_fn <- function(Cn, upper_bound, lower_bound, sigma_UB, sigma_LB, alpha, n_obs){
  
#  pnorm(Cn + sqrt(n_obs)*( (upper_bound - lower_bound) / max(sigma_LB, sigma_UB) ) ) - pnorm(-Cn) - alpha
  
#}

Cn_fn <- function(Cn, upper_bound, lower_bound, sigma_UB, sigma_LB, alpha, n_obs){
  
  pnorm(Cn + ( (upper_bound - lower_bound) / max(sigma_LB, sigma_UB) ) ) - pnorm(-Cn) - alpha
  
}


#' @param outcome outcome vector
#' @param assign_treat treatment assignment vector
#' @param comply compliance indicator
#' @param n_bootstrap number of bootstrap samples to draw
#' @param conf_level desired confidence level for intervals
#' 
#' Returns the CIs constructed as in Imbens and Manski 2004.
#' 
#' Paper: https://doi.org/10.1111/j.1468-0262.2004.00555.x.
#' 
#' Code borrows heavily from https://github.com/cran/GJRM/blob/master/R/mb.r.
#' 
#' sqrt(n) is removed from CI calculation, as I believe
#' IM are working with the root-N-scaled estimator 
#' when they include root N in their formula.
#' Including sqrt(n) results in very narrow CIs.
get_ITTc_CI_IM <- function(outcome, assign_treat, comply, n_bootstrap = 5000, conf_level = 0.95){ 
  
  dat <- data.frame(assign_treat, outcome, comply) %>%
    na.omit()
  
  n_obs <- length(assign_treat)
  m_index <- c(1:n_obs)
  UB_vec <- LB_vec <- rep(NA, n_bootstrap)
  
  # estimate SE via the bootstrap
  for(i in 1:n_bootstrap){
    
    boot_ind <- sample(m_index, size = n_obs, replace = TRUE)
    boot_samp <- dat[boot_ind,]
    est_bounds  <- get_ITTc_bounds(outcome = boot_samp$outcome,
                                   assign_treat = boot_samp$assign_treat,
                                   comply = boot_samp$comply) 
    
    UB_vec[i] <- est_bounds$ITTc_upper
    LB_vec[i] <- est_bounds$ITTc_lower
    
  }
  
  se_UB <- sd(UB_vec, na.rm = TRUE)
  se_LB <- sd(LB_vec, na.rm = TRUE)
  
  ##############
  
  est_bounds <- get_ITTc_bounds(outcome = dat$outcome,
                                assign_treat = dat$assign_treat,
                                comply = dat$comply)
  
  Cn <- try(uniroot(Cn_fn_2, interval = c(-5,5), 
                    upper_bound = est_bounds$ITTc_upper, lower_bound = est_bounds$ITTc_lower, 
                    sigma_UB = se_UB, sigma_LB = se_LB, 
                    alpha = 1 - conf_level, n_obs = n_obs), silent = TRUE)
  
  ## note for later: change if alpha changes...
  if (inherits(Cn, "try-error")) {
    Cn <- 1.645
  } else {Cn <- abs(Cn$root)}
  
  CI_lower <- est_bounds$ITTc_lower - Cn*sd_LB   
  CI_upper <- est_bounds$ITTc_upper + Cn*sd_UB
  
  out <- list(upper_bound = est_bounds$ITTc_upper,
              lower_bound = est_bounds$ITTc_lower,
              CI_upper = CI_upper,
              CI_lower = CI_lower) 
  
  return(out)
  
}

#' @param outcome outcome vector
#' @param assign_treat treatment assignment vector
#' @param comply compliance indicator
#' @param n_bootstrap number of bootstrap samples to draw
#' @param conf_level desired confidence level for intervals
#' 
#' Returns CI described in Stoye 2021, which avoids the 
#' implicit superefficiency assumption in IM 2004.
#' 
#' Paper: https://arxiv.org/abs/2010.10484.
get_ITTc_CI_stoye <- function(outcome, assign_treat, comply, n_bootstrap = 5000, alpha = 0.05){ 
  
  dat <- data.frame(assign_treat, outcome, comply) %>%
    na.omit()
  
  n_obs <- length(assign_treat)
  m_index <- c(1:n_obs)
  UB_vec <- LB_vec <- rep(NA, n_bootstrap)
  
  # estimate SE via the bootstrap
  for(i in 1:n_bootstrap){
    
    boot_ind <- sample(m_index, size = n_obs, replace = TRUE)
    boot_samp <- dat[boot_ind,]
    est_bounds  <- get_ITTc_bounds(outcome = boot_samp$outcome,
                                   assign_treat = boot_samp$assign_treat,
                                   comply = boot_samp$comply) 
    
    UB_vec[i] <- est_bounds$ITTc_upper
    LB_vec[i] <- est_bounds$ITTc_lower
    
  }
  
  se_UB <- sd(UB_vec, na.rm = TRUE)
  se_LB <- sd(LB_vec, na.rm = TRUE)
  
  ##############
  
  est_bounds <- get_ITTc_bounds(outcome = dat$outcome,
                                assign_treat = dat$assign_treat,
                                comply = dat$comply)
  
  c_hat <- qnorm(1 - alpha)
  
  CI_theta_lower <- est_bounds$ITTc_lower - c_hat*se_LB   
  CI_theta_upper <- est_bounds$ITTc_upper + c_hat*se_UB
  
  theta_star <- (est_bounds$ITTc_lower*se_UB + est_bounds$ITTc_upper*se_LB) / (se_UB + se_LB)
  
  # I just assume the worst case for rho, so sqrt(2*2*rho) = sqrt(2*2*1) = 2
  sigma_star <- (2*se_LB*se_UB) / (se_UB + se_LB)
  
  z_star <- qnorm(1 - alpha/2)
  
  CI_star_lower <- theta_star - z_star*sigma_star
  CI_star_upper <- theta_star + z_star*sigma_star
  
  CI_upper <- max(CI_theta_upper, CI_star_upper)
  CI_lower <- min(CI_theta_lower, CI_star_lower)
  
  out <- list(upper_bound = est_bounds$ITTc_upper,
              lower_bound = est_bounds$ITTc_lower,
              CI_upper = CI_upper,
              CI_lower = CI_lower) 
  
  return(out)
  
}


get_one_bounds <- function(treat_name = "treat", outcome_name, 
                           comply_name, alpha, dat) {
  
  dat_for_analysis <- dat %>%
    select(!!sym(treat_name), !!sym(outcome_name), !!sym(comply_name)) %>%
    rename(treat = !!sym(treat_name),
           outcome = !!sym(outcome_name),
           comply = !!sym(comply_name)) %>%
    filter(!is.na(outcome))
  
  ITTc_bounds <- get_ITTc_CI_stoye(outcome = dat_for_analysis$outcome,
                                   assign_treat = dat_for_analysis$treat,
                                   comply = dat_for_analysis$comply,
                                   alpha = alpha)
  
  upper_bound <- ITTc_bounds$upper_bound
  lower_bound <- ITTc_bounds$lower_bound
  CI_upper <- ITTc_bounds$CI_upper
  CI_lower <- ITTc_bounds$CI_lower
  
  res_df <- data.frame(outcome = outcome_name,
                       comply_type = comply_name,
                       upper_bound = upper_bound,
                       lower_bound = lower_bound,
                       CI_upper = CI_upper,
                       CI_lower = CI_lower)
  
  return(res_df)
  
}

