
# internal function to check user input
# based on https://github.com/r-lidar/lidR/blob/master/R/utils_assertive.R

# Capture the caller's expression cheaply and deparse it only for error messages,
# matching lazyeval::expr_text().
assert_text <- function(expr) paste0(deparse(expr, width.cutoff = 60L), collapse = "\n")

# Accept a vector if all values are at least zero.
assert_all_are_non_negative = function(x)
{
  x. <- lazyeval::expr_find(x)
  if (!all(x >= 0))
    stop(glue::glue("Values of {assert_text(x.)} are not all positive or null."), call. = FALSE)
}


# Require strictly positive values.
assert_all_are_positive = function(x)
{
  x. <- lazyeval::expr_find(x)
  if (!all(x > 0))
    stop(glue::glue("Values of {assert_text(x.)} are not all positive."), call. = FALSE)
}


# Require all values to fall between a and b, inclusive.
assert_all_are_in_closed_range = function(x, a, b)
{
  x. <- lazyeval::expr_find(x)
  if (!all(x >= a) | !all(x <= b))
    stop(glue::glue("Values of {assert_text(x.)} are not all in range [{a}, {b}]."), call. = FALSE)
}

# Apply the historical scalar check. Missingness and finiteness are caller policies.
assert_is_a_number = function(x)
{
  x. <- lazyeval::expr_find(x)
  if (!is.numeric(x) | length(x) > 1)
    stop(glue::glue("{assert_text(x.)} is not a number."), call. = FALSE)
}


# Require a positive scalar after checking its type.
assert_is_positive = function(x)
{
  x. <- lazyeval::expr_find(x)
  if (!(x > 0))
    stop(glue::glue("Value of {assert_text(x.)} is not positive."), call. = FALSE)
}

# Load an optional namespace or throw an error naming the missing package.
assert_package_is_installed = function(x)
{
  if (!requireNamespace(x, quietly = TRUE))
    stop(glue::glue("Package '{x}' is required for this function to work."), call. = FALSE) 
}
