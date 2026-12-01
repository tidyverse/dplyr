expect_no_error <- function(object, ...) {
  expect_error({{ object }}, NA, ...)
}
expect_no_warning <- function(object, ...) {
  expect_warning({{ object }}, NA, ...)
}

# vctrs displays factors using a hash of their levels, which varies with rlang.
snapshot_factor_levels <- function(...) {
  factors <- list(...)
  function(output) {
    for (x in factors) {
      label <- paste0("factor<", paste(levels(x), collapse = ", "), ">")
      output <- gsub(vctrs::vec_ptype_full(x), label, output, fixed = TRUE)
    }
    output
  }
}
