## Submission

This is a new submission.

## Test environments

* Windows (GitHub Actions), R 4.6.2
* macOS (GitHub Actions), R 4.6.2
* Ubuntu (GitHub Actions), R-devel, R 4.6.2 and R 4.5.3
* Ubuntu 24.04 (local), R-devel, R 4.6.2, R 4.3.3 and R 4.1.3

## R CMD check results

0 errors | 0 warnings | 0 notes, apart from the note that this is a new submission.

## Comments

* The paper that describes the method is under review. Its reference and DOI will be added to
  the Description field when it is published.
* Functions that use random numbers use a given or a fixed seed, so that a run can be repeated.
  They put the user's '.Random.seed' back when they end; this is
  the only object of the global environment that the package touches.
* The examples of tarp_benchmark(), and those that build on it, are in \donttest{} because they
  make a panel of 195 countries, which can take more than 5 seconds.
