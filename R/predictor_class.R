#' Create an object of class "predictor"
#'
#' @param f a function that gives the probability mass/distribution function of
#'   a random variable.
#' @param predictor_type a character describing the random variable. Either 
#'   "discrete" or "continuous".
#' @param lb,ub if \code{predictor_type == "continuous"} double giving the
#'   lower/upper bound of the pdf \code{f}.
#' @param support if \code{predictor_type == "discrete"} vector of the support 
#'   of the pmf for \code{f}.
#'
#' @return an object of class \code{"predictor"}.
#' @examples
#' new_predictor(
#'   f = function(x0) dnorm(x0, mean = 0, sd = 1),
#'   predictor_type = "continuous", lb = -Inf, ub = Inf
#' )
#' @seealso \code{\link{new_predictor_normal}},
#'   \code{\link{new_predictor_snp}} and \code{\link{new_predictor_binary}}.
#'
#'
#' @export
new_predictor <- function(f = function() {}, predictor_type = character(), 
                          lb, ub, support) {
  x <- list(f = f, predictor_type = predictor_type)

  if (!missing(lb) & !missing(ub)) {
    x <- c(x, lb = lb, ub = ub)
  } else if (!missing(support)) {
    x <- c(x, list(support = support))
  }

  validate_predictor(x)
  class(x) <- "predictor"
  return(x)
}

validate_predictor <- function(x) {
  stopifnot(is.function(x$f))
  if (!is.character(x$predictor_type) || length(x$predictor_type) != 1L ||
      !(x$predictor_type %in% c("discrete", "continuous"))) {
    stop(
      'Invalid argument to predictor_type ',
      '(Currently supports "discrete" and "continuous")'
    )
  }

  if (x$predictor_type == "discrete") {
    if (!is.numeric(x$support) || length(x$support) < 1L ||
        !all(is.finite(x$support))) {
      stop("`support` must be a non-empty numeric vector of finite values.")
    }
  } else {
    if (!is.numeric(x$lb) || length(x$lb) != 1L || is.na(x$lb) ||
        !is.numeric(x$ub) || length(x$ub) != 1L || is.na(x$ub) ||
        x$lb >= x$ub) {
      stop("`lb` and `ub` must be single numeric values with `lb < ub`.")
    }
  }
}

validate_scalar_numeric <- function(x, name) {
  if (missing(x) || !is.numeric(x) || length(x) != 1L || !is.finite(x)) {
    stop(paste0("`", name, "` must be a single finite numeric value."))
  }
}

validate_probability <- function(x, name) {
  validate_scalar_numeric(x, name)
  if (x < 0 || x > 1) {
    stop(paste0("`", name, "` must be between 0 and 1."))
  }
}


#' Shortcut to create a predictor object for a continuous variable
#'
#' \code{new_predictor_normal} calls \code{new_predictor}
#'
#' @param mean predictor mean (double).
#' @param sd predictor standard deviation (double)
#'
#' @inherit new_predictor return
#'
#' @importFrom stats dnorm
#'
#' @examples
#' new_predictor_normal(mean = 10, sd = 1)
#' @export
new_predictor_normal <- function(mean, sd) {
  validate_scalar_numeric(mean, "mean")
  validate_scalar_numeric(sd, "sd")
  if (sd <= 0) {
    stop("`sd` must be strictly positive.")
  }

  new_predictor(
    f = function(x0) dnorm(x0, mean = mean, sd = sd),
    predictor_type = "continuous", lb = -Inf, ub = Inf
  )
}

#' Shortcut to create a predictor object for a SNP's minor allele counts
#'
#' \code{new_predictor_snp} calls \code{new_predictor}
#'
#' @param maf minor allele frequency
#'
#' @inherit new_predictor return
#'
#' @examples
#' new_predictor_snp(maf = 0.3)
#' @export
new_predictor_snp <- function(maf) {
  validate_probability(maf, "maf")
  if (maf > 0.5) {
    warning(
      "`maf` is greater than 0.5; minor allele frequency is typically in [0, 0.5]."
    )
  }

  new_predictor(
    f = function(x0) dbinom(x0, size = 2, prob = maf),
    predictor_type = "discrete", support = 0:2
  )
}

#' Shortcut to create a predictor object for a binary variable
#'
#' \code{new_predictor_binary} calls \code{new_predictor}
#'
#' @param p probability of success (predictor mean)
#'
#' @inherit new_predictor return
#'
#' @importFrom stats dbinom
#'
#' @examples
#' new_predictor_binary(p = 0.75)
#' @export
new_predictor_binary <- function(p) {
  validate_probability(p, "p")

  new_predictor(
    f = function(x0) dbinom(x0, size = 1, prob = p),
    predictor_type = "discrete", support = 0:1
  )
}
