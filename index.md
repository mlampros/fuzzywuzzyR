## fuzzywuzzyR

  

The **fuzzywuzzyR** package is a fuzzy string matching implementation of
the [thefuzz](https://github.com/seatgeek/thefuzz) python package
(previously *fuzzywuzzy*). It uses the [Levenshtein
Distance](https://en.wikipedia.org/wiki/Levenshtein_distance) to
calculate the differences between sequences. More details on the
functionality of fuzzywuzzyR can be found in the
[blog-post](https://mlampros.github.io/2017/04/13/fuzzywuzzyR_package/)
and in the package Vignette.

  

### **System Requirements**

  

- Python (\>= 3.8)

- [thefuzz](https://github.com/seatgeek/thefuzz) (the successor of the
  *fuzzywuzzy* Python package)

  

Both are **installed automatically**: if no Python configuration is
selected, the [reticulate](https://github.com/rstudio/reticulate) R
package creates a temporary Python environment with them the first time
that a function of *fuzzywuzzyR* uses Python.

  

To use your own Python configuration, install *thefuzz* in it,

``` bash
python3 -m pip install thefuzz
```

and select it in a new R session before the first use of *fuzzywuzzyR*,

``` r

reticulate::use_python("/path/to/python", required = TRUE)
```

The following function returns TRUE if all Python modules are available,

``` r

fuzzywuzzyR::check_availability()
```

  

### **Installation of the fuzzywuzzyR package**

  

To install the package from CRAN use,

``` r


install.packages('fuzzywuzzyR')
```

  

and to download the latest version from Github use the *install_github*
function of the remotes package,  
  

``` r


remotes::install_github(repo = 'mlampros/fuzzywuzzyR')
```

  
Use the following link to report bugs/issues,  
  

<https://github.com/mlampros/fuzzywuzzyR/issues>

  

### **Citation:**

If you use the code of this repository in your paper or research please
cite both **fuzzywuzzyR** and the **original software**
<https://CRAN.R-project.org/package=fuzzywuzzyR/citation.html>:

  

``` r
@Manual{,
  title = {{fuzzywuzzyR}: Fuzzy String Matching in R},
  author = {Lampros Mouselimis},
  year = {2026},
  note = {R package version 1.1.0},
  url = {https://CRAN.R-project.org/package=fuzzywuzzyR},
}
```

  
