
#' Isothermal Baranyi model
#'
#' Baranyi growth model as defined by Baranyi and Roberts (1994). We use the solution
#' calculated by Poschet et al. (2005, doi: https://doi.org/10.1016/j.ijfoodmicro.2004.10.008)
#' after log-transformation according to MONTE CARLO ANALYSIS FOR MICROBIAL GROWTH CURVES,
#' by Oksuz and Buzrul.
#'
#' @param times Numeric vector of storage times
#' @param logN0 Initial log microbial count
#' @param mu Maximum specific growth rate (in ln CFU/[t])
#' @param lambda Lag phase duration
#' @param logNmax Maximum log microbial count
#'
#' @return Numeric vector with the predicted microbial count.
#'
log_add_exp <- function(a, b) {
  m <- pmax(a, b)
  ifelse(is.infinite(m), m, m + log(exp(a - m) + exp(b - m)))
}

log_baranyi_num <- function(u, v) {
  n <- max(length(u), length(v))
  if (n == 0L) {
    return(numeric(0))
  }
  u_vec <- rep_len(u, n)
  v_vec <- rep_len(v, n)
  pos_v <- is.finite(v_vec) & (v_vec >= 0)
  out <- rep(NA_real_, n)
  if (any(pos_v)) {
    uv <- u_vec[pos_v] - v_vec[pos_v]
    vv <- v_vec[pos_v]
    l1 <- ifelse(vv == 0, -Inf, log(-expm1(-vv)))
    out[pos_v] <- log_add_exp(l1, uv)
  }
  if (any(!pos_v)) {
    idx <- !pos_v
    out[idx] <- log(1 + exp(u_vec[idx] - v_vec[idx]) - exp(-v_vec[idx]))
  }
  out
}

iso_Baranyi <- function(times, logN0, mu, lambda, logNmax) {
  
  ln10 <- log(10)
  u <- ln10 * mu * times
  v <- ln10 * mu * lambda
  d <- ln10 * (logNmax - logN0)
  
  ln_num <- log_baranyi_num(u, v)
  
  if (d >= 0) {
    ln_em1d <- if (d == 0) -Inf else if (d > 700) d else log(expm1(d))
    ln_den <- log_add_exp(ln_num, ln_em1d)
    logN <- logNmax + (ln_num - ln_den) / ln10
  } else {
    num <- 1 + exp(u - v) - exp(-v)
    den <- exp(u - v) - exp(-v) + exp(d)
    logN <- logNmax + log10(num / den)
  }
  
  logN
  
}

#' Isothermal Baranyi model without lag phase
#'
#' Baranyi growth model as defined by Baranyi and Roberts (1994). We use the solution
#' calculated by Poschet et al. (2005, doi: https://doi.org/10.1016/j.ijfoodmicro.2004.10.008)
#' after log-transformation according to MONTE CARLO ANALYSIS FOR MICROBIAL GROWTH CURVES,
#' by Oksuz and Buzrul.
#'
#' @inheritParams iso_Baranyi
#'
#' @return Numeric vector with the predicted microbial count.
#'
iso_Baranyi_noLag <- function(times, logN0, mu, logNmax) {
  
  iso_Baranyi(times, logN0, mu, lambda = 0, logNmax)
  
}

#' Isothermal Baranyi model without stationary phase
#'
#' Baranyi growth model as defined by Baranyi and Roberts (1994). We use the solution
#' calculated by Poschet et al. (2005, doi: https://doi.org/10.1016/j.ijfoodmicro.2004.10.008)
#' after log-transformation according to MONTE CARLO ANALYSIS FOR MICROBIAL GROWTH CURVES,
#' by Oksuz and Buzrul.
#'
#' @inheritParams iso_Baranyi
#'
#' @return Numeric vector with the predicted microbial count.
#'
iso_Baranyi_noStat <- function(times, logN0, mu, lambda) {
  
  ln10 <- log(10)
  u <- ln10 * mu * times
  v <- ln10 * mu * lambda
  
  ln_num <- log_baranyi_num(u, v)
  logN <- logN0 + ln_num / ln10
  
  logN
  
}

#' Reparameterized Gompertz model
#'
#' Reparameterized Gompertz growth model defined by Zwietering et al. (1990).
#'
#' @inheritParams iso_Baranyi
#' @param C Difference between `logN0` and the maximum log-count.
#'
#' @return Numeric vector with the predicted microbial count.
#' 
#' @aliases modGompertz gompertz
#'
iso_repGompertz <- function(times, logN0, C, mu, lambda) {
  
  # mu <- mu/log(10)
  
  exponent <- (mu/C)*exp(1)*(lambda - times) +1
  
  logN <- logN0 + C*exp( -exp( exponent ) )
  
  # logN <- logN0 + C*(exp(-exp( exp(1)*(mu/C)*(lambda-times)+1 )))
  
  logN
  
}

#' Trilinear growth model
#'
#' Trilinear growth model defined by Buchanan et al. (1997).
#'
#' @inheritParams iso_Baranyi
#'
#' @return Numeric vector with the predicted microbial count.
#'
trilinear_model <- function(times, logN0, mu, lambda, logNmax) {
  
  # mu <- mu/log(10)
  
  logN <- logN0 + mu*(times - lambda)
  logN[times < lambda] <- logN0
  logN[logN>logNmax] <- logNmax
  
  logN
  
  
}

#' Logistic growth model
#' 
#' @inheritParams iso_repGompertz
#' 
#' @return Numeric vector with the predicted microbial count
#' 
logistic_model <- function(times, logN0, mu, lambda, C) {
  
  # mu <- mu/log(10)
  
  logN <- logN0 + C/(1 + exp(4*mu/C*(lambda-times) + 2))
  
  logN
}

#' Richards growth model
#' 
#' @inheritParams iso_repGompertz
#' @param nu Parameter describing the transition between growth phases
#' 
richards_model <- function(times, logN0, mu, lambda, C, nu) {
  
  if (nu == 0) {
    return(iso_repGompertz(times, logN0, C, mu, lambda))
  }
  if (nu <= -1) {
    return(rep(NA_real_, length(times)))
  }
  
  exp_part <- 1 + nu + mu / C * (1 + nu)^(1 + 1 / nu) * (lambda - times)
  
  if (nu > 0) {
    log_inner <- ifelse(exp_part > 700, log(nu) + exp_part, log1p(nu * exp(pmin(exp_part, 700))))
    logN <- logN0 + C * exp(-log_inner / nu)
  } else {
    log_mag <- log(abs(nu)) + exp_part
    logN <- ifelse(
      log_mag >= 0,
      logN0,
      logN0 + C * exp(-log(-expm1(pmin(log_mag, 0))) / nu)
    )
  }
  
  logN
  
}

#' Loglinear model
#' 
#' @inheritParams iso_repGompertz
#' 
loglinear_model <- function(times, logN0, mu) {
  
  logN <- logN0 + mu*times
  
  logN
  
}

#' Bilinear model with lag phase
#' 
#' @inheritParams trilinear_model
#' 
bilinear_lag <- function(times, logN0, mu, lambda) {
  
  logN <- logN0 + mu*(times - lambda)
  logN[times < lambda] <- logN0
  # logN[logN>logNmax] <- logNmax
  
  logN
  
}

#' Bilinear model with stationary phase
#' 
#' @inheritParams trilinear_model
#' 
bilinear_stationary <- function(times, logN0, mu, logNmax) {
  
  logN <- logN0 + mu*times
  # logN[times < lambda] <- logN0
  logN[logN>logNmax] <- logNmax
  
  logN
  
}

#' Isothermal microbial growth
#' 
#' @description 
#' `r lifecycle::badge("superseded")`
#' 
#' The function [predict_isothermal_growth()] has been superseded by the top-level
#' function [predict_growth()], which provides a unified approach for growth modelling.
#' 
#' Regardless of that, it can still be used to predict population growth under static 
#' environmental conditions (i.e. using primary models).
#'
#' @param model_name Character defining the growth model.
#' @param times Numeric vector of storage times for the predictions.
#' @param model_pars Named vector or list defining the values of the model parameters.
#' @param check Whether to do basic checks (TRUE by default).
#' @param logbase_mu Base of the logarithm the growth rate is referred to. 
#' By default, the same as logbase_logN. See vignette about units for details. 
#' @param logbase_logN Base of the logarithm for the population size. By default,
#' 10 (i.e. log10). See vignette about units for details.
#'
#' @return An instance of [IsothermalGrowth()].
#'
#' @importFrom tibble tibble
#'
#' @export
#'
#' @examples
#' ## Define the simulations parameters
#'
#' my_model <- "modGompertz"
#' my_pars <- list(logN0 = 2, C = 6, mu = .2, lambda = 25)
#' my_time <- seq(0, 100, length = 1000)
#'
#' ## Do the simulation
#'
#' static_prediction <- predict_isothermal_growth(my_model, my_time, my_pars)
#'
#' ## Plot the results
#'
#' plot(static_prediction)
#'
#'
predict_isothermal_growth <- function(model_name, times, model_pars, check = TRUE,
                                      logbase_mu = logbase_logN, logbase_logN = 10) {

  ## Check the model parameters
  
  model_pars <- as.list(model_pars)
  
  if (isTRUE(check)) {
    
    check_primary_pars(model_name, model_pars)
    
  }
  
  ## Apply the logbase transformation to mu
  
  simul_pars <- model_pars
  
  simul_pars$mu <- simul_pars$mu/log(10, base = logbase_mu)
  
  ## Convert logN0, C and logNmax to log10
  
  simul_pars$C <- simul_pars$C*log10(logbase_logN)
  simul_pars$logN0 <- simul_pars$logN0*log10(logbase_logN)
  simul_pars$logNmax <- simul_pars$logNmax*log10(logbase_logN)
  
  ## Calculate the prediction
  
  logN <- switch(model_name,
                 modGompertz = iso_repGompertz(times, simul_pars$logN0, simul_pars$C,
                                               simul_pars$mu, simul_pars$lambda),
                 Baranyi = iso_Baranyi(times, simul_pars$logN0, simul_pars$mu,
                                       simul_pars$lambda, simul_pars$logNmax),
                 Baranyi_noLag = iso_Baranyi_noLag(times, simul_pars$logN0, simul_pars$mu,
                                                   simul_pars$logNmax),
                 Baranyi_noStationary = iso_Baranyi_noStat(times, simul_pars$logN0, simul_pars$mu,
                                                           simul_pars$lambda),
                 Trilinear = trilinear_model(times, simul_pars$logN0, simul_pars$mu,
                                             simul_pars$lambda,simul_pars$logNmax),
                 Logistic = logistic_model(times, simul_pars$logN0, simul_pars$mu,
                                           simul_pars$lambda, simul_pars$C),
                 Richards = richards_model(times, simul_pars$logN0, simul_pars$mu,
                                           simul_pars$lambda, simul_pars$C,
                                           simul_pars$nu),
                 Loglinear = loglinear_model(times, simul_pars$logN0, simul_pars$mu),
                 Bilinear_lag = bilinear_lag(times, simul_pars$logN0, simul_pars$mu, simul_pars$lambda),
                 Bilinear_stationary = bilinear_stationary(times, simul_pars$logN0, simul_pars$mu, simul_pars$logNmax),
                 
                 
                 stop(paste("Unknown model:", model_name))
                 )
  
  ## Convert logN to logbase_logN
  
  logN <- logN/log10(logbase_logN)
  
  ## Prepare the output
  
  my_sim <- tibble(time = times, logN = logN)
  
  out <- list(simulation = my_sim,
              model = model_name,
              pars = model_pars,
              logbase_mu = logbase_mu,
              logbase_logN = logbase_logN
  )
  
  class(out) <- c("IsothermalGrowth", class(out))
  
  out
  
}








