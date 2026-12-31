
# 'pandas' is used only in the tests ( data.frame as input ). It has no effect if a Python configuration is selected
reticulate::py_require("pandas")


#.......................................
# skip a test if python is not available      [ see: https://github.com/rstudio/reticulate/tree/master/tests/testthat ]
#.......................................

skip_test_if_no_python <- function() {

  testthat::skip_on_cran()             # the first use of Python can download Python and its modules

  if (!isTRUE(try(reticulate::py_available(initialize = TRUE), silent = TRUE)))
    testthat::skip("Python bindings not available for testing")
}


#.........................................
# skip a test if a module is not available      [ see: https://github.com/rstudio/reticulate ]
#.........................................

skip_test_if_no_module <- function(MODULE) {    # MODULE is of type character string ( length(MODULE) >= 1 )

  module_exists <- FALSE

  try({
    if (length(MODULE) == 1) {
      module_exists <- reticulate::py_module_available(MODULE)}
    else {
      module_exists <- sum(as.vector(sapply(MODULE, function(x) reticulate::py_module_available(x)))) == length(MODULE)
    }
  }, silent=TRUE)

  if (!module_exists) {
    testthat::skip(paste0(paste(MODULE, collapse = ", "), " is not available for testthat-testing"))
  }
}
