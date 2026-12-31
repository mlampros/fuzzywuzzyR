# This function checks if all relevant python modules are available

This function checks if all relevant python modules are available

## Usage

``` r
check_availability()
```

## Details

If no Python configuration was selected, then `reticulate` installs the
required modules in a temporary Python environment the first time that
Python is used (see
[`py_require`](https://rstudio.github.io/reticulate/reference/py_require.html))
