# Crosswalk and coverage checks ---------------------------------------------

pairs_match <- function(actual, expected) {
  actual <- actual[c("parent", "child")]
  expected <- expected[c("parent", "child")]
  return(
    !anyNA(actual) &&
      !anyDuplicated(actual) &&
      !anyDuplicated(expected) &&
      dplyr::setequal(actual, expected)
  )
}

keys_match <- function(actual, expected) {
  return(
    !anyNA(actual) &&
      !anyDuplicated(actual) &&
      !anyDuplicated(expected) &&
      setequal(actual, expected)
  )
}

weights_close <- function(crosswalk, columns, tolerance = 1e-12) {
  weights <- as.matrix(crosswalk[columns])
  if (any(!is.finite(weights) | weights < 0 | weights > 1)) {
    return(FALSE)
  }
  sums <- rowsum(weights, crosswalk$parent)
  return(all(abs(sums - 1) <= tolerance))
}

weights_match <- function(actual, expected, tolerance = 1e-9) {
  if (!pairs_match(actual, expected)) {
    return(FALSE)
  }

  columns <- c("parent", "child", "weight_pop", "weight_jobs")
  joined <- dplyr::inner_join(
    actual[columns],
    expected[columns],
    by = c("parent", "child"),
    suffix = c("_actual", "_expected"),
    relationship = "one-to-one"
  )
  return(isTRUE(all(
    abs(joined$weight_pop_actual - joined$weight_pop_expected) <= tolerance &
      abs(joined$weight_jobs_actual - joined$weight_jobs_expected) <= tolerance
  )))
}

same_missing <- function(actual, expected) {
  return(identical(is.na(actual), is.na(expected)))
}

sum_observed <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  return(sum(x, na.rm = TRUE))
}

recode_od <- function(od, crosswalk) {
  lookup <- crosswalk$parent
  names(lookup) <- crosswalk$child
  recoded <- dplyr::mutate(
    od,
    origin = unname(lookup[as.character(origin)]),
    destination = unname(lookup[as.character(destination)])
  )
  if (anyNA(recoded[c("origin", "destination")])) {
    cli::cli_abort(
      "The OD matrix contains zone IDs missing from the crosswalk."
    )
  }
  return(dplyr::summarise(
    recoded,
    trips = sum_observed(trips),
    .by = c(origin, destination)
  ))
}
