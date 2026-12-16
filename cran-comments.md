## R CMD check results

0 errors | 0 warnings | 1 note

Two URLs are flagged as "possibly invalid". Both return 403 to automated
requests but are reachable in a browser.


## Fix for current CRAN check problems

This patch release fixes both problems shown on the CRAN check page for
unsum 0.3.0, as requested by 2027-01-11:

* Test ERROR on r-oldrel-windows-x86_64: a test drew its inputs at random and
  happened to draw a sample size of 1, for which `closure_generate()` returned
  wrong results. This was not specific to the platform. The function now throws
  an error for such sample sizes, and the tests no longer use random inputs.

* Install WARNING on M1mac ("built for newer 'macOS' version"): C code in the
  vendored 'Rust' crates was compiled for the SDK's macOS version. src/Makevars
  now passes the deployment target in R's `CC` on to cargo.


## Please also note

* There are currently no references describing the methods in the package.
  (I will add a reference once there is a manuscript.)

* CRAN checks previously flagged file writing operations in tools/config.R,
  which is a script to create Makevars files. The config.R script is used by
  many 'Rust'-based packages. I believe this to be a false positive.
