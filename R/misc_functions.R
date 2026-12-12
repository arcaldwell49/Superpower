ci_binom = function(centx,n,conf_level=.95){
  p <- centx/100
  x <- p*n
  alpha <- 1 - conf_level
  alpha2 <- 0.5 * alpha
  z <- qnorm(1 - alpha2)
  z2 <- z * z
  # Wilson, E. B. (1927). Probable Inference, the Law of Succession, and Statistical Inference. Journal of the American Statistical Association, 22(158), 209–212. https://doi.org/10.1080/01621459.1927.10502953 
  p1 <- p + 0.5 * z2/n
  p2 <- z * sqrt((p * (1 - p) + 0.25 * z2/n)/n)
  p3 <- 1 + z2/n
  lcl <- (p1 - p2)/p3
  ucl <- (p1 + p2)/p3
  res = c(lcl,ucl)
  return(res)
}



smean.sdl = function (x, mult = 1, na.rm = TRUE) {
  if (na.rm) 
    x <- x[!is.na(x)]
  n <- length(x)
  if (n == 0) 
    return(c(Mean = NA, Lower = NA, Upper = NA))
  xbar <- sum(x)/n
  sd <- sqrt(sum((x - xbar)^2)/(n - 1))
  c(Mean = xbar, Lower = xbar - mult * sd, Upper = xbar + 
      mult * sd)
}
# input validation for formula building --------
# Factor names and emmeans specifications are pasted into model formulas that
# are later evaluated by afex/emmeans. Anything other than a plain, syntactic
# R name would be evaluated as code (e.g., `I(system("..."))`), so these
# checks must run before any formula is built from user-supplied text.

check_factor_names <- function(factornames) {
  factornames <- as.character(factornames)
  ok <- !is.na(factornames) &
    nzchar(factornames) &
    grepl("^[A-Za-z][A-Za-z0-9.]*$", factornames) &
    factornames == make.names(factornames)
  if (!all(ok)) {
    stop("Factor names must be syntactically valid R names: start with a letter ",
         "and contain only letters, numbers, or periods (no spaces, underscores, ",
         "or other symbols). Invalid factor name(s): ",
         paste0("\"", factornames[!ok], "\"", collapse = ", "),
         call. = FALSE)
  }
  if (anyDuplicated(factornames)) {
    stop("Factor names must be unique.", call. = FALSE)
  }
  invisible(TRUE)
}

check_emm_comp <- function(emm_comp, factornames) {
  emm_comp <- as.character(emm_comp)
  if (length(emm_comp) != 1 || is.na(emm_comp) ||
      !grepl("^[A-Za-z0-9.|*+: ]+$", emm_comp)) {
    stop("emm_comp may only contain factor names separated by \"+\", \"*\", \":\", or \"|\".",
         call. = FALSE)
  }
  terms <- strsplit(trimws(emm_comp), "[|*+: ]+")[[1]]
  terms <- terms[nzchar(terms)]
  if (length(terms) == 0 || !all(terms %in% factornames)) {
    stop("emm_comp may only reference factors in the design: ",
         paste(factornames, collapse = ", "),
         call. = FALSE)
  }
  invisible(TRUE)
}
