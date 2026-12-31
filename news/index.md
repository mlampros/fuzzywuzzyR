# Changelog

## fuzzywuzzyR 1.1.0

- The package uses the Python package *thefuzz*, the successor of
  *fuzzywuzzy*, which is not maintained any more. **Scores can change**,
  because *thefuzz* computes them with the *rapidfuzz* Python package:
  - *Partial_ratio*, *Partial_token_sort_ratio* and
    *Partial_token_set_ratio* find the best matching part of the longer
    string more reliably, therefore many scores are higher. *WRATIO* and
    *UWRATIO* (and the methods of the *FuzzExtract* class, which use
    *WRATIO* by default) are based on them.
  - *Full_process* now replaces also an underscore with a space, which
    affects all scores that use it.
  - *Ratio* and the *SequenceMatcher* class give the same results as
    before.
- *Dedupe* now returns a character vector also if it removes duplicates
  (previously it returned a Python object).
- Python and *thefuzz* don’t have to be installed beforehand: if no
  Python configuration is selected, then *reticulate* installs them in a
  temporary environment the first time that they are used. This requires
  *reticulate* (\>= 1.41.0). An existing Python configuration is used as
  before, and must include *thefuzz*.
- The modules are now also found if Python was not started before
  loading the package (previously this gave the error ‘attempt to apply
  non-function’). I removed the corresponding startup message.
- The *decoding* parameter has no effect any more. It applied only to
  Python 2, and with recent versions of *reticulate* it gave an error.
- *check_availability()* returns FALSE if a Python module is missing
  (previously it returned TRUE).

## fuzzywuzzyR 1.0.6

CRAN release: 2025-09-03

- I re-generated the documentation as requested from the CRAN Team.
  Moreover, I modified the README.md file by removing Python 2 and also
  the installation instructions for Mac OSX and Windows which were
  outdated. Users of the `fuzzywuzzyR` package will find the required
  information for the Python configuration in the
  [reticulate](https://github.com/rstudio/reticulate) Github repository.

## fuzzywuzzyR 1.0.5

CRAN release: 2021-09-11

- I’ve added a ‘packageStartupMessage’ informing the user in case of the
  error ‘attempt to apply non-function’ that s/he has to use the
  ‘reticulate::py_config()’ before loading the package (in a new R
  session)

## fuzzywuzzyR 1.0.4

CRAN release: 2021-05-07

- I’ve added the *CITATION* file in the *inst* directory

## fuzzywuzzyR 1.0.3

CRAN release: 2018-02-26

I added an exception in the additional tests, to avoid Solaris OS throw
an error if python is not available

## fuzzywuzzyR 1.0.2

CRAN release: 2018-01-18

I added the *decoding* parameter to the following classes :
*FuzzExtract*, *FuzzMatcher* and *FuzzUtils*. The *decoding* parameter
does not apply to the *GetCloseMatches* and *SequenceMatcher* classes,
because there isn’t any *force_ascii* parameter in the *difflib* python
library. The *decoding* parameter applies only to python 2
configurations, as in python 3 character strings are decoded to unicode
by default. For reference, see the following github issue :
<https://github.com/mlampros/fuzzywuzzyR/issues/3>

## fuzzywuzzyR 1.0.1

CRAN release: 2017-08-04

I added links to the github repository (master repository, issues).

## fuzzywuzzyR 1.0.0

CRAN release: 2017-04-11
