# tidygate 1.0.20

* Removed use of `purrr::when()`, which is defunct in purrr 1.3.0.
* Maintainer is William Hutchison, as in the CRAN 1.0.19 release.

# tidygate 1.0.17

* Replace defunct `purrr::when()` with intermediate variables and plain
  `if`/`else`, for compatibility with purrr >= 1.0.0.
