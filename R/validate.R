validate_residue_csv <- function(df) {
  if (nrow(df) == 0) {
    return("The file is empty.")
  }

  if (!"date" %in% names(df)) {
    return("The file needs a 'date' column.")
  }

  if (all(is.na(as.Date(df$date, optional = TRUE)))) {
    return("The 'date' column has no readable dates (expected YYYY-MM-DD).")
  }

  products <- setdiff(names(df), "date")
  if (length(products) == 0) {
    return("The file needs at least one product column.")
  }

  not_numeric <- products[!vapply(df[products], is.numeric, logical(1))]
  if (length(not_numeric) > 0) {
    return(paste("These columns should be numbers:", paste(not_numeric, collapse = ", ")))
  }

  NULL
}

with_message <- function(expr, prefix = "Error: ") {
  res <- tryCatch(expr, error = function(e) e, warning = function(w) w)
  if (inherits(res, "condition")) validate(paste0(prefix, conditionMessage(res))) # only if res is an error or warning
  res
}
