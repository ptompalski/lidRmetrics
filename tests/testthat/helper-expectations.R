expect_legacy <- function(expr, reference, label = NULL) {
  actual <- without_warnings(expr)
  expected <- without_warnings(reference)
  expect_identical(actual$warnings, expected$warnings, info = label)
  differences <- metric_differences(actual$value, expected$value)
  expect_true(length(differences$failures) == 0L,
              info = paste(c(label, differences$failures), collapse = "\n"))
}
