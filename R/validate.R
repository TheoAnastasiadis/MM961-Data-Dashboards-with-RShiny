validate_residue_csv <- function(df) {
  # file cannot be empty
  if (nrow(df) == 0) {
    return("The file is empty.")
  }

  # date needs to be in columns (names)
  if (!"date" %in% names(df)) {
    return("The file needs a 'date' column.")
  }

  # date values need to be parsable (YYYY-MM-DD)
  if (all(is.na(as.Date(df$date, optional = TRUE)))) {
    return("The 'date' column has no readable dates (expected YYYY-MM-DD).")
  }

  # At least one more column (no info about possible values from catalogue)
  products <- setdiff(names(df), "date")
  if (length(products) == 0) {
    return("The file needs at least one product column.")
  }

  # Other column values should be parsable (numeric)
  not_numeric <- products[!vapply(df[products], is.numeric, logical(1))]
  if (length(not_numeric) > 0) {
    return(paste("These columns should be numbers:", paste(not_numeric, collapse = ", ")))
  }

  NULL
}

with_message <- function(expr, prefix = "Error: ") {
  # safely run expr
  res <- tryCatch(expr, error = function(e) e, warning = function(w) w)
  # Errors and Warnings have class `condition`
  if (inherits(res, "condition")) validate(paste0(prefix, conditionMessage(res))) # only if res is an error or warning
  res
}
