

# https://github.com/rstudio/reticulate


FUZZ <- NULL; DIFFLIB <- NULL; EXTRACT <- NULL; UTILS <- NULL; BUILTINS <- NULL;


.onLoad <- function(libname, pkgname) {

  # the python packages that 'reticulate' installs in a temporary environment, if the user has not selected a python configuration
  reticulate::py_require("thefuzz")

  # delay load the modules ( python will only be started when they are accessed via $ )
  BUILTINS <<- reticulate::import("builtins", delay_load = TRUE)

  FUZZ <<- reticulate::import("thefuzz.fuzz", delay_load = TRUE)

  UTILS <<- reticulate::import("thefuzz.utils", delay_load = TRUE)

  EXTRACT <<- reticulate::import("thefuzz.process", delay_load = TRUE)

  DIFFLIB <<- reticulate::import("difflib", delay_load = TRUE)
}
