dictionary_path <- here::here("analysis", "panel-dictionary-2017-2023")
read_dictionary <- function(name) {
  return(utils::read.csv(file.path(dictionary_path, name), encoding = "UTF-8"))
}

variables <- read_dictionary("variables.csv")
categories <- read_dictionary("categories.csv")
prices <- read_dictionary("income-prices.csv")

get_domain <- function(id) {
  return(categories[categories$domain == id, , drop = FALSE])
}

recode_category <- function(x, domain, year) {
  values <- get_domain(domain)
  raw_column <- paste0("codes_", year)
  codes <- strsplit(values[[raw_column]], "|", fixed = TRUE)
  lookup <- rep(values$category, lengths(codes))
  names(lookup) <- unlist(codes)
  return(unname(lookup[as.character(x)]))
}

parent_category <- function(x, domain) {
  values <- get_domain(domain)
  return(values$parent[match(x, values$category)])
}

bin_values <- function(x, domain, lower_inclusive) {
  out <- rep(NA_character_, length(x))
  values <- get_domain(domain)
  for (i in seq_len(nrow(values))) {
    lower <- values$lower[i]
    upper <- values$upper[i]
    eligible <- is.finite(x) &
      (if (lower_inclusive || i == 1L) x >= lower else x > lower) &
      (is.na(upper) | x <= upper)
    out[eligible] <- values$category[i]
  }
  return(out)
}
