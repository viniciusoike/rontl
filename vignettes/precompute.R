# Runs the vignette against the live API and stores the result.
#
# The package build must not depend on the ONTL server, so
# vignettes/transportebr.Rmd holds the output of
# vignettes/transportebr.Rmd.orig. Edit the .orig file, install the package,
# and run this script from the package root.

# Download the bulk file again instead of reusing a cached copy.
options(transportebr.cache_dir = tempfile("transportebr-"))

knitr::knit(
  here::here("vignettes", "transportebr.Rmd.orig"),
  output = here::here("vignettes", "transportebr.Rmd")
)
