# rontl

rontl gives R access to the datasets of Brazil's National Transport and
Logistics Observatory (ONTL), maintained by Infra S.A. It covers highway,
rail, air and water transport: crashes, traffic, freight, infrastructure
and the statistical yearbook.

The package is in early development.

## Installation

``` r
# install.packages("pak")
pak::pak("viniciusoike/rontl")
```

## Usage

`ontl_catalog()` lists every dataset, and `ontl_search()` filters the list
by name or description.

``` r
library(rontl)

ontl_search("pedagio")
```
