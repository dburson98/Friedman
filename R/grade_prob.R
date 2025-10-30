#' Estimate Acceptance Probability (Toy Example)
#' @param train data.frame with predictors + binary 'accepted' (0/1)
#' @param newdata data.frame with same predictors
#' @return numeric vector of probabilities
#' @export
grade_prob <- function(train, newdata) {
  stopifnot(is.data.frame(train), is.data.frame(newdata))
  if (!"accepted" %in% names(train)) stop("train must contain 'accepted'")
  preds <- setdiff(names(train), "accepted")
  f <- stats::as.formula(paste("accepted ~", paste(preds, collapse = " + ")))
  fit <- stats::glm(f, data = train, family = stats::binomial())
  as.numeric(stats::predict(fit, newdata = newdata, type = "response"))
}
