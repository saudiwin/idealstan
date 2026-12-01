## Submission

This is an update from version 1.0 to 1.1. It adds multidimensional ideal points,
correlated discriminations, binomial outcomes and estimation with 'stanr', and fixes
a number of bugs (see NEWS.md).

## Test environments
* macOS Tahoe 26.7.3 (aarch64), R 4.6.1

## R CMD check results

0 errors | 0 warnings | 0 notes

* The incoming feasibility check lists `cmdstanr` and `stanr` in Suggests as not
  in a mainstream repository. They are available from
  <https://stan-dev.r-universe.dev> and <https://andrjohns.r-universe.dev>, given
  in Additional_repositories (`cmdstanr` was also suggested in version 1.0). The
  package checks that either is installed before estimating a model, and the tests
  and examples that need them are skipped on CRAN.

## Downstream dependencies
None.
