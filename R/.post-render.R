# Load Packages -----

library(beepr)
library(cffr)
library(codemetar)
library(groomr) # github.com/danielvartan/groomr
library(here)
library(rutils) # github.com/danielvartan/rutils

# Remove Empty Lines from `README.md` -----

here("README.md") |> remove_blank_line_dups()

# Update Package Versions in `DESCRIPTION` -----

update_pkg_versions()

# Update Package Year in `LICENSE` and `inst/CITATION` -----

here("inst", "CITATION") |> update_pkg_year()

# Update `cffr` and `codemeta` -----

cff_write()
write_codemeta()

# Check If the Script Ran Successfully -----

beep(1)

Sys.sleep(3)
