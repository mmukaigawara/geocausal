#' Perform superthinning tests
#'
#' @description
#' `dx_supthin()` performs superthinning tests to examine model validity.
#'
#' @param hfr hyperframe
#' @param dep_var The name of the dependent variable.
#' Since we need to obtain the observed density of treatment events,
#' `dep_var` should be the name of the treatment variable.
#' @param indep_var vector of names of independent variables (covariates)
#' @param window owin object
#' @param rescale conversion as needed (namely when the unit of distance of the owin object is in meters).
#' By default = 1 (no conversion)
#' @param max_r max distance in which the envelope tests are performed
#' @param n_sample the number of points to sample. by default = 1000, if the number of points are smaller than this, no sampling is performed
#' @param nsim the number of simulations to perform for the envelope tests
#' @param unit distance units after conversion. By default "km"
#'
#' @returns A list of resulting dataframe (`result_data`), windows (`window_list`), data for distance quantiles,
#' and a window object for the entire window
#'
#' @details `dx_supthin()` assesses model validity through superthinning. It fits
#' a Poisson point process model with `spatstat.model::mppm()`, then for each time
#' period thins the observed points and superposes simulated points so that, under
#' a correctly specified model, the combined pattern is approximately homogeneous
#' Poisson at the constant rate `cval`. `cval` is the average per-period intensity
#' (total number of points divided by the number of periods times the area), so that
#' observed and simulated points contribute comparably to the combined pattern.
#' Global envelope tests on the L- and
#' K-functions (`spatstat.explore::envelope()`) are computed on the pooled,
#' optionally subsampled (`n_sample`), pattern using `nsim` simulations out to
#' `max_r`. The returned `supthin` data frame stacks the L- and K-function
#' envelopes for plotting.
#'
#' @references
#' Papadogeorgou, G., Imai, K., Lyall, J. and Li, F. (2022). Causal inference with spatio-temporal data: estimating the effects of airstrikes on insurgent violence in Iraq. \emph{Journal of the Royal Statistical Society Series B}, 84(5), 1969--1999. \doi{10.1111/rssb.12548}
#'
#' Mukaigawara, M., Imai, K., Lyall, J. and Papadogeorgou, G. (2025). Spatiotemporal causal inference with arbitrary spillover and carryover effects. arXiv preprint. \doi{10.48550/arXiv.2504.03464}
#'
#' @seealso [get_obs_dens()]
#'
#' @family diagnostic functions
#'
#' @examples
#' \donttest{
#' # Prepare data: airstrikes (treatment) in Iraq, 2006 (first 60 days)
#' dat <- airstrikes_2006[airstrikes_2006$type == "Airstrike", ]
#' dat$type <- "airstrike"
#' dat$time <- as.numeric(dat$date - min(dat$date) + 1)
#' dat <- dat[dat$time <= 60, ]
#' hfr <- get_hfr(data = dat, col = "type", window = iraq_window,
#'                time_col = "time", time_range = c(1, 60),
#'                coordinates = c("longitude", "latitude"), combine = FALSE)
#' hfr$dist_bag <- rep(list(get_dist_focus(window = iraq_window, lon = 44.366,
#'                                         lat = 33.315, ndim = 64)), nrow(hfr))
#'
#' # Superthinning test (use a larger nsim in real applications)
#' supthin <- dx_supthin(hfr, dep_var = "airstrike", indep_var = "dist_bag",
#'                       window = iraq_window, nsim = 19)
#' }

dx_supthin <- function(hfr, dep_var, indep_var, window,
                       rescale = 1, max_r = 50, n_sample = 1000,
                       nsim = 1000, unit = "km") {

  text_form <- paste0(dep_var, " ~ ", paste(indep_var, collapse = " + "))
  message("Fitting the model...\n")
  mod <- spatstat.model::mppm(as.formula(text_form), data = hfr) #Fit mppm

  # Set the critical value and rescale the map to km -----
  lambda_im <- predict(mod, type = "trend") # Prediction

  w_km <- spatstat.geom::rescale(spatstat.geom::Window(lambda_im$trend[[1]]), rescale, "km")
  total_area_km <- spatstat.geom::area(w_km)
  total_points <- sum(sapply(hfr[[dep_var]], function(x) x$n))

  # Per-period rate: lambda_im is a per-period intensity, so the superthinning
  # constant must be on the same scale (average intensity of one period)
  cval_km <- total_points / (nrow(hfr) * total_area_km)

  # Perform the superthinning loop -----
  superthinning_result <- lapply(1:nrow(lambda_im), function(x) {

    # Rescale inputs for each time period to km
    lambda_oneperiod <- spatstat.geom::rescale(lambda_im$trend[[x]], rescale, unit)
    X <- spatstat.geom::rescale(hfr[[dep_var]][[x]], rescale, unit)

    # Define Residual Intensity (c - lambda)
    lambda_resid <- spatstat.geom::eval.im(pmax(cval_km - lambda_oneperiod, 0))

    # Thinning
    if(X$n == 0) {
      X_super <- spatstat.random::rpoispp(lambda_resid)
      Y <- spatstat.geom::superimpose(superposed = X_super, W = w_km, check = FALSE)
    } else {
      lambda_at_points <- lambda_oneperiod[X, drop = FALSE]
      lambda_at_points[is.na(lambda_at_points) | lambda_at_points <= 0] <- 1e-20 # Edge cases

      thin_prob <- cval_km / lambda_at_points
      thin_prob[thin_prob > 1] <- 1
      thin_prob[thin_prob < 0] <- 0

      # Apply Thinning and Superposition
      keep <- stats::rbinom(X$n, size = 1, prob = thin_prob) == 1
      X_thinned <- X[keep]
      X_super <- spatstat.random::rpoispp(lambda_resid)

      Y <- spatstat.geom::superimpose(thinned = X_thinned, superposed = X_super, W = w_km, check = FALSE)
    }
    return(Y)
  })

  # Aggregate Results
  # check = FALSE: duplicates across time periods are legitimate; skip the warning
  Y_all_km <- do.call(spatstat.geom::superimpose,
                      c(superthinning_result, list(check = FALSE)))
  Y_all_km <- spatstat.geom::unmark(Y_all_km)

  # Global Envelope Test (Optimized for Memory)
  if (Y_all_km$n > n_sample) {
    # Generate a random selection of indices
    idx <- sample(seq_len(Y_all_km$n), size = n_sample, replace = FALSE)
    Y_sub <- Y_all_km[idx]
    # Recalculate cval specifically for this sample size/area
    cval_sub <- n_sample / spatstat.geom::area(w_km)

  } else {
    # If not many points exist, perform the test without sampling
    # (the pooled pattern has rate = number of pooled points / area)
    Y_sub <- Y_all_km
    cval_sub <- Y_all_km$n / spatstat.geom::area(w_km)
  }

  # Now run the envelope
  E_lfunc <- spatstat.explore::envelope(
    Y_sub,
    fun = spatstat.explore::Lest,
    transform = expression(. - r),
    nsim = nsim,
    simulate = expression(spatstat.random::rpoispp(cval_sub, win = w_km)),
    global = TRUE,
    rmax = max_r,
    savefuns = TRUE
  )

  E_kfunc <- spatstat.explore::envelope(
    Y_sub,
    fun = spatstat.explore::Kest,
    nsim = nsim,
    simulate = expression(spatstat.random::rpoispp(cval_sub, win = w_km)),
    global = TRUE,
    rmax = max_r,
    correction = "best",
    savefuns = TRUE
  )

  # Results
  env_l <- as.data.frame(E_lfunc)
  env_l$fx <- "l"
  env_k <- as.data.frame(E_kfunc)
  env_k$fx <- "k"

  env_rest <- rbind(env_l, env_k)

  class(env_rest) <- c("supthin", "data.frame")

  return(env_rest)

}
