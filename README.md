
<!-- README.md is generated from README.Rmd. Please edit that file -->

# transportebr

<!-- badges: start -->

[![R-CMD-check](https://github.com/viniciusoike/transportebr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/viniciusoike/transportebr/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

transportebr downloads datasets from Brazil’s National Transport and
Logistics Observatory ([ONTL](https://ontl.infrasa.gov.br/)), maintained
by Infra S.A. They cover highway, rail, air and water transport:
crashes, traffic, freight, infrastructure and the statistical yearbook.
The server filters the rows, so a query for one highway or one year
downloads only the rows you need.

ONTL does not document this API, and it may change without notice.

## Installation

``` r
# install.packages("pak")
pak::pak("viniciusoike/transportebr")
```

## Find a dataset

Every function starts with `tbr_`, short for transportebr.
`tbr_catalog()` lists every dataset. `tbr_search()` filters the list by
name, description or slug and ignores case and accents. The `slug`
identifies a dataset in the other functions.

``` r
library(transportebr)

tbr_search("sinistros em rodovias")[c("slug", "name", "bulk_file")]
#> # A tibble: 2 × 3
#>   slug                                    name                         bulk_file
#>   <chr>                                   <chr>                        <chr>    
#> 1 dprf_vitimasemacidentesrodoviasfederais Vítimas em sinistros em rod… 127.zip  
#> 2 dprf_acidenterodoviafederal             Sinistros em rodovias feder… 128.csv
```

`tbr_meta()` lists the columns of a dataset, with a sample value.

``` r
tbr_meta("dprf_acidenterodoviafederal")
#> # A tibble: 38 × 3
#>    column                        type                        sample             
#>    <chr>                         <chr>                       <chr>              
#>  1 int_idaacidenterodoviafederal integer                     1                  
#>  2 vhr_inaacidenterodoviafederal character varying           1069183            
#>  3 dte_datainversa               timestamp without time zone 2012-03-03 00:00:00
#>  4 int_ano                       integer                     2012               
#>  5 vhr_diadasemana               character varying           Sábado             
#>  6 vhr_horario                   character varying           19:45:00           
#>  7 int_codigoibgeuf              integer                     -2                 
#>  8 vhr_uf                        character varying           SI                 
#>  9 vhr_rodovia                   character varying           -1                 
#> 10 flt_km                        double precision            0                  
#> # ℹ 28 more rows
```

## Example: crashes on one highway

`tbr_get()` takes filters as `column = value`. This query returns the
crashes that the Federal Highway Police (PRF) recorded on BR-116 in the
state of São Paulo in 2025.

``` r
crashes <- tbr_get(
  "dprf_acidenterodoviafederal",
  int_ano = 2025,
  vhr_uf = "SP",
  vhr_rodovia = "116",
  clean = TRUE
)
dim(crashes)
#> [1] 3247   38
```

With `clean = TRUE`, column names lose their type prefix:
`vhr_causadoacidente` becomes `causadoacidente`. The summary below uses
dplyr, which transportebr does not install.

``` r
library(dplyr)

crashes |>
  summarise(
    crashes = n(),
    deaths = sum(qtdmortos),
    .by = causadoacidente
  ) |>
  slice_max(crashes, n = 5)
#> # A tibble: 5 × 3
#>   causadoacidente                                          crashes deaths
#>   <chr>                                                      <int>  <int>
#> 1 Reação Tardia Ou Ineficiente Do Condutor                     806     17
#> 2 Ausência De Reação Do Condutor                               661     31
#> 3 Manobra De Mudança De Faixa                                  263      7
#> 4 Trafegar Com Motocicleta (Ou Similar) Entre As Faixas        198      4
#> 5 Condutor Deixou De Manter Distância Do Veículo Da Frente     178      2
```

## Full history

Some datasets have a file with every record, listed in the `bulk_file`
column of the catalog. `tbr_download()` caches the file and returns its
path, and `tbr_read_bulk()` reads it. The reader needs the readr
package.

``` r
path <- tbr_download("antaq_cargaconteinerizada")
cargo <- tbr_read_bulk(path)
```

[Getting started with
transportebr](https://github.com/viniciusoike/transportebr/blob/main/vignettes/transportebr.Rmd)
covers filters on several values, request limits and bulk files.
