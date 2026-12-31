
[![R-CMD-check](https://github.com/mlampros/fuzzywuzzyR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mlampros/fuzzywuzzyR/actions/workflows/R-CMD-check.yaml)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/fuzzywuzzyR)](https://CRAN.R-project.org/package=fuzzywuzzyR)
[![Downloads](https://cranlogs.r-pkg.org/badges/grand-total/fuzzywuzzyR?color=blue)](https://www.r-pkg.org/pkg/fuzzywuzzyR)
[![status](https://tinyverse.netlify.app/badge/fuzzywuzzyR)](https://CRAN.R-project.org/package=fuzzywuzzyR)


## fuzzywuzzyR
<br>

The **fuzzywuzzyR** package is a fuzzy string matching implementation of the [thefuzz](https://github.com/seatgeek/thefuzz) python package (previously *fuzzywuzzy*). It uses the [Levenshtein Distance](https://en.wikipedia.org/wiki/Levenshtein_distance) to calculate the differences between sequences. More details on the functionality of fuzzywuzzyR can be found in the [blog-post](https://mlampros.github.io/2017/04/13/fuzzywuzzyR_package/) and in the package Vignette.


<br>

### **System Requirements**

<br>

* Python (>= 3.8)

* [thefuzz](https://github.com/seatgeek/thefuzz) (the successor of the *fuzzywuzzy* Python package)

<br>

Both are **installed automatically**: if no Python configuration is selected, the [reticulate](https://github.com/rstudio/reticulate) R package creates a temporary Python environment with them the first time that a function of *fuzzywuzzyR* uses Python.

<br>

To use your own Python configuration, install *thefuzz* in it,

```bash
python3 -m pip install thefuzz
```

and select it in a new R session before the first use of *fuzzywuzzyR*,

```R
reticulate::use_python("/path/to/python", required = TRUE)
```

The following function returns TRUE if all Python modules are available,

```R
fuzzywuzzyR::check_availability()
```

<br>

### **Installation of the fuzzywuzzyR package**

<br>

To install the package from CRAN use, 

```R

install.packages('fuzzywuzzyR')


```
<br>

and to download the latest version from Github use the *install_github* function of the remotes package,
<br><br>

```R

remotes::install_github(repo = 'mlampros/fuzzywuzzyR')

```
<br>
Use the following link to report bugs/issues,
<br><br>

[https://github.com/mlampros/fuzzywuzzyR/issues](https://github.com/mlampros/fuzzywuzzyR/issues)

<br>

### **Citation:**

If you use the code of this repository in your paper or research please cite both **fuzzywuzzyR** and the **original software** [https://CRAN.R-project.org/package=fuzzywuzzyR/citation.html](https://CRAN.R-project.org/package=fuzzywuzzyR/citation.html):

<br>

```R
@Manual{,
  title = {{fuzzywuzzyR}: Fuzzy String Matching in R},
  author = {Lampros Mouselimis},
  year = {2026},
  note = {R package version 1.1.0},
  url = {https://CRAN.R-project.org/package=fuzzywuzzyR},
}
```

<br>
