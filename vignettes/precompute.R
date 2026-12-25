# Runs the vignette against the live API and stores the result.
#
# The package build must not depend on the ONTL server, so vignettes/rontl.Rmd
# holds the output of vignettes/rontl.Rmd.orig. Edit the .orig file, install
# the package, and run this script from the package root.

# Download the bulk file again instead of reusing a cached copy.
options(rontl.cache_dir = tempfile("rontl-"))

knitr::knit(
  here::here("vignettes", "rontl.Rmd.orig"),
  output = here::here("vignettes", "rontl.Rmd")
)
