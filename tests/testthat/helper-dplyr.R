expect_no_error <- function(object, ...) {
  expect_error({{ object }}, NA, ...)
}
expect_no_warning <- function(object, ...) {
  expect_warning({{ object }}, NA, ...)
}

# data.table uses data.frame subsetting inside the dplyr namespace.
with_dt <- function(dt, expr) {
  eval(substitute(expr), list(dt = dt), globalenv())
}
