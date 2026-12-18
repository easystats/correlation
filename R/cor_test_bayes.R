#' @keywords internal
.cor_test_bayes <- function(
  data,
  x,
  y,
  ci = 0.95,
  method = "pearson",
  bayesian_prior = "medium",
  bayesian_ci_method = "hdi",
  bayesian_test = c("pd", "rope", "bf"),
  ...
) {
  # Kendall (van Doorn et al. 2018) does not use BayesFactor
  if (tolower(method) %in% c("kendall", "ken", "k")) {
    return(.cor_test_bayes_kendall(
      data,
      x,
      y,
      ci = ci,
      bayesian_prior = bayesian_prior,
      bayesian_ci_method = bayesian_ci_method,
      bayesian_test = bayesian_test,
      ...
    ))
  }

  insight::check_if_installed("BayesFactor")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  if (tolower(method) %in% c("spearman", "spear", "s")) {
    var_x <- datawizard::ranktransform(var_x, sign = FALSE, method = "average")
    var_y <- datawizard::ranktransform(var_y, sign = FALSE, method = "average")
    method <- "Bayesian Spearman"
  } else if (tolower(method) == "gaussian") {
    var_x <- stats::qnorm(rank(var_x) / (length(var_x) + 1))
    var_y <- stats::qnorm(rank(var_y) / (length(var_y) + 1))
    method <- "Bayesian Gaussian rank"
  } else {
    method <- "Bayesian Pearson"
  }

  out <- .cor_test_bayes_base(
    x,
    y,
    var_x,
    var_y,
    ci = ci,
    bayesian_prior = bayesian_prior,
    bayesian_ci_method = bayesian_ci_method,
    bayesian_test = bayesian_test,
    ...
  )

  # Add method
  out$Method <- method
  out
}


#' @keywords internal
.cor_test_bayes_base <- function(
  x,
  y,
  var_x,
  var_y,
  ci = 0.95,
  bayesian_prior = "medium",
  bayesian_ci_method = "hdi",
  bayesian_test = c("pd", "rope", "bf"),
  method = "pearson",
  ...
) {
  insight::check_if_installed("BayesFactor")

  if (x == y) {
    # Avoid error in the case of perfect correlation
    rez <- suppressWarnings(BayesFactor::correlationBF(
      stats::rnorm(1000),
      stats::rnorm(1000),
      rscale = bayesian_prior
    ))
    params <- parameters::model_parameters(
      rez,
      dispersion = FALSE,
      ci = ci,
      ci_method = bayesian_ci_method,
      test = bayesian_test,
      rope_range = c(-0.1, 0.1),
      rope_ci = 1,
      ...
    )
    if ("Median" %in% names(params)) {
      params$Median <- 1
    }
    if ("Mean" %in% names(params)) {
      params$Mean <- 1
    }
    if ("MAP" %in% names(params)) {
      params$MAP <- 1
    }
    if ("SD" %in% names(params)) {
      params$SD <- 0
    }
    if ("MAD" %in% names(params)) {
      params$MAD <- 0
    }
    if ("CI_low" %in% names(params)) {
      params$CI_low <- 1
    }
    if ("CI_high" %in% names(params)) {
      params$CI_high <- 1
    }
    if ("pd" %in% names(params)) {
      params$pd <- 1
    }
    if ("ROPE_Percentage" %in% names(params)) {
      params$ROPE_Percentage <- 0
    }
    if ("BF" %in% names(params)) params$BF <- Inf
  } else {
    rez <- suppressWarnings(BayesFactor::correlationBF(
      var_x,
      var_y,
      rscale = bayesian_prior
    ))
    params <- parameters::model_parameters(
      rez,
      dispersion = FALSE,
      ci = ci,
      ci_method = bayesian_ci_method,
      test = bayesian_test,
      rope_range = c(-0.1, 0.1),
      rope_ci = 1,
      ...
    )
    # validation check: do we have a BF column?
    if (is.null(params$BF)) {
      params$BF <- NA
    }
  }

  # Rename coef
  if (sum(names(params) %in% c("Median", "Mean", "MAP")) == 1) {
    names(params)[names(params) %in% c("Median", "Mean", "MAP")] <- "rho"
  }

  # Remove useless columns
  params[names(params) %in% c("Effects", "Component")] <- NULL

  # Prepare output
  params <- params[names(params) != "Parameter"]
  params$Parameter1 <- x
  params$Parameter2 <- y
  params[unique(c("Parameter1", "Parameter2", names(params)))]
}

# CI method label of a Bayesian result, as `parameters::model_parameters()`
# names it ("HDI", "ETI", ...); `NULL` for Shepherd's Pi, which has no
# Bayesian CI method
#' @keywords internal
.bayesian_ci_method_label <- function(method, bayesian_ci_method) {
  if (tolower(method) %in% c("shepherd", "sheperd", "shepherdspi", "pi")) {
    return(NULL)
  }
  toupper(bayesian_ci_method[1])
}
