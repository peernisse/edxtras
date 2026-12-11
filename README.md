
<!-- README.md is generated from README.Rmd. Please edit that file -->

# edxtras <a href="[https://peernisse.github.io/edxtras/](https://peernisse.github.io/edxtras/)"><img src="man/figures/logo.png" align="right" height="138" alt="edxtras website" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Pkg-Version](https://badgen.net/static/Pkg-Version/1.2.0/blue?icon=%5Bgitlab%5D)]()
[![R-Version](https://badgen.net/static/R-Version/%3E=3.5/blue?icon=%5Bgitlab%5D)]()

[![R-CMD-check](https://github.com/peernisse/edxtras/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/peernisse/edxtras/actions/workflows/R-CMD-check.yaml)
[![test-coverage](https://github.com/peernisse/edxtras/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/peernisse/edxtras/actions/workflows/test-coverage.yaml)
[![pkgdown](https://github.com/peernisse/edxtras/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/peernisse/edxtras/actions/workflows/pkgdown.yaml)
<!-- badges: end -->

This package supports data validation and quality control monitoring for
electronic data exchange (EDX) programs. The functions herein were
designed to help validate data sets coming from laboratories and health
clinics (e.g., hospitals), though can be applied anywhere routine data
validation is implemented in R.

## Installation

This package is not currently on CRAN. You can install `edxtras` from
GitHub like so:

``` r
library(remotes)
remotes::install_github("peernisse/edxtras")
```

## Background

The `edxtras` package has been developed at the Utah Department of
Health and Human Services (DHHS), Division of Population Health
Informatics Program (DPHIP). Functions in the package are developed to
aid in ongoing validation of laboratory and health clinic data reported
to assess reporter compliance with public health reporting regulations,
namely, Utah Admin. Code R386-702, the Communicable Disease Rule.

## Contribution

- Browse the source code at [this
  link](https://github.com/peernisse/edxtras)
- You can report a bug or issues at [this
  link](https://github.com/peernisse/edxtras/issues/new)
- You can submit a pull request at [this
  link](https://github.com/peernisse/edxtras/compare)

## Examples

<!--
This is a basic example to run completeness and validity validation on a dataframe using the default QA validRules:
&#10;<details>
  <summary>Example Code</summary>
&#10;
``` r
library(edxtras)
print(validRules()) # shows the default rules
&#10;# Simple example ----
## validRules() is used by makeValidData
&#10;df <- data.frame(
  'myindex' = c('Bob', 'Bob', 'Larry'),
  'lastname' = c('AAA', 'BBB', 'CCC'),
  'gender' = c('Male', 'Female', 'M A L E'),
  'norule' = c('A', 'B', 'C')
)
makeValidData(df, indexCol = 'myindex', filtRep = 'Bob')
makeValidData(df, indexCol = 'myindex', filtRep = 'Larry')
```
</details>
<br/>
-->

This is an example of using several `edxtras` validation functions with
a 10M row data frame:

<details>

<summary>

Example Code
</summary>

``` r
library(edxtras)

# Make dataframe of 10 million rows and use custom rules ----
# Note: Adjust 'n' if you want faster README rendering times
n <- 10000000
set.seed(42)

myDF <- data.frame(
  'numbers' = sample(c(84121, 85236, 65987, NA_real_), n, replace = TRUE),
  'chars' = sample(c('word', 'sentence of words', 'Bob', '42', '1111'), n, replace = TRUE),
  'dates' = sample(seq.Date(as.Date('2021-01-01'), Sys.Date() + 100, 'days'), n, replace = TRUE)
)
head(myDF)
#>   numbers             chars      dates
#> 1   84121 sentence of words 2021-10-21
#> 2   84121 sentence of words 2022-05-08
#> 3   84121              1111 2024-06-29
#> 4   84121 sentence of words 2024-05-05
#> 5   85236                42 2021-02-19
#> 6      NA sentence of words 2023-04-25
str(myDF)
#> 'data.frame':    10000000 obs. of  3 variables:
#>  $ numbers: num  84121 84121 84121 84121 85236 ...
#>  $ chars  : chr  "sentence of words" "sentence of words" "1111" "sentence of words" ...
#>  $ dates  : Date, format: "2021-10-21" "2022-05-08" ...

# Hypothetical validation requirements ----
## Find missing numbers in "numbers"
## Find numeric characters in "chars"
## Find dates older than 2 years or any dates in the future in "dates"

# Set up named list of rules ----
rules <- list(
  'numbers' = function(x) is.na(as.numeric(x)),
  'chars' = function(x) grepl('[^0-9]', x),
  'dates' = function(x) {
    !is.na(as.POSIXct(x, format = "%m/%d/%Y")) &
      as.POSIXct(x, format = "%m/%d/%Y") <= as.POSIXct(Sys.Date()) &
      as.POSIXct(x, format = "%m/%d/%Y") > as.POSIXct(Sys.Date() - 2 * 365)
  }
)

# Create validation rules list with validRules() ----
# ?edxtras::validRules
myNewRules <- validRules(rules, ruleset = 'myCustomRules')
print(myNewRules)
#> # A tibble: 3 × 3
#>   Ruleset       Name    Rule                                                    
#>   <chr>         <chr>   <chr>                                                   
#> 1 myCustomRules numbers "function (x) \nis.na(as.numeric(x))"                   
#> 2 myCustomRules chars   "function (x) \ngrepl(\"[^0-9]\", x)"                   
#> 3 myCustomRules dates   "function (x) \n{\n    !is.na(as.POSIXct(x, format = \"…
as.data.frame(myNewRules)
#>         Ruleset    Name
#> 1 myCustomRules numbers
#> 2 myCustomRules   chars
#> 3 myCustomRules   dates
#>                                                                                                                                                                                                         Rule
#> 1                                                                                                                                                                        function (x) \nis.na(as.numeric(x))
#> 2                                                                                                                                                                          function (x) \ngrepl("[^0-9]", x)
#> 3 function (x) \n{\n    !is.na(as.POSIXct(x, format = "%m/%d/%Y")) & as.POSIXct(x, format = "%m/%d/%Y") <= as.POSIXct(Sys.Date()) & as.POSIXct(x, format = "%m/%d/%Y") > as.POSIXct(Sys.Date() - 2 * 365)\n}

# Validate a single column (returns percent TRUE) ----
# ?edxtras::validateColumn
validateColumn(df = myDF, col = 'numbers', rulesObj = myNewRules, ruleset = 'myCustomRules')
#> [1] 25
validateColumn(df = myDF, col = 'chars', rulesObj = myNewRules, ruleset = 'myCustomRules')
#> [1] 60
validateColumn(df = myDF, col = 'dates', rulesObj = myNewRules, ruleset = 'myCustomRules')
#> [1] 32.1

# Validate the dataframe (returns percent TRUE in each column; NA if no rule match) ----
# ?edxtras::validateDF
validateDF(df = myDF, rulesObj = myNewRules, ruleset = 'myCustomRules')
#> # A tibble: 1 × 3
#>   numbers chars dates
#>     <dbl> <dbl> <dbl>
#> 1      25    60  32.1
system.time(
  validateDF(df = myDF, rulesObj = myNewRules, ruleset = 'myCustomRules')
)
#>    user  system elapsed 
#>    1.29    0.05    1.36

# Validate dataframe for completeness and validity ----
## Add a grouping column to loop on
myDF$Groups <- c(rep('A', n * 0.05), rep('B', n * 0.05), rep('C', n * 0.9))
head(myDF)
#>   numbers             chars      dates Groups
#> 1   84121 sentence of words 2021-10-21      A
#> 2   84121 sentence of words 2022-05-08      A
#> 3   84121              1111 2024-06-29      A
#> 4   84121 sentence of words 2024-05-05      A
#> 5   85236                42 2021-02-19      A
#> 6      NA sentence of words 2023-04-25      A
table(myDF$Groups)
#> 
#>       A       B       C 
#>  500000  500000 9000000

# ?edxtras::makeValidData
makeValidData(
  df = myDF, indexCol = 'Groups', filtRep = 'A',
  rulesObj = myNewRules, ruleset = 'myCustomRules'
)
#> # A tibble: 2 × 5
#>   Groups metric       numbers chars dates
#>   <fct>  <chr>          <dbl> <dbl> <dbl>
#> 1 A      Completeness      75   100   100
#> 2 A      Validity          25    60    32

system.time(
  makeValidData(
    df = myDF, indexCol = 'Groups', filtRep = 'A',
    rulesObj = myNewRules, ruleset = 'myCustomRules'
  )
)
#>    user  system elapsed 
#>    0.50    0.05    0.55

## With for loop ----
output <- data.frame()

system.time(
  for (i in unique(myDF$Groups)) {
    out <- makeValidData(
      df = myDF, indexCol = 'Groups', filtRep = i,
      rulesObj = myNewRules, ruleset = 'myCustomRules'
    )
    output <- rbind(output, out)
  }
)
#>    user  system elapsed 
#>    3.25    0.65    3.92
output
#> # A tibble: 6 × 5
#>   Groups metric       numbers chars dates
#>   <fct>  <chr>          <dbl> <dbl> <dbl>
#> 1 A      Completeness    75   100   100  
#> 2 A      Validity        25    60    32  
#> 3 B      Completeness    74.9 100   100  
#> 4 B      Validity        25.1  59.9  32  
#> 5 C      Completeness    75   100   100  
#> 6 C      Validity        25    60    32.2

## With purrr::map_df() ----
grps <- unique(myDF$Groups)
system.time(
  output <- purrr::map_df(
    seq_along(grps),
    ~ makeValidData(
      df = myDF, indexCol = 'Groups', filtRep = grps[[.x]],
      rulesObj = myNewRules, ruleset = 'myCustomRules'
    )
  )
)
#>    user  system elapsed 
#>    2.94    0.69    3.71
output
#> # A tibble: 6 × 5
#>   Groups metric       numbers chars dates
#>   <fct>  <chr>          <dbl> <dbl> <dbl>
#> 1 A      Completeness    75   100   100  
#> 2 A      Validity        25    60    32  
#> 3 B      Completeness    74.9 100   100  
#> 4 B      Validity        25.1  59.9  32  
#> 5 C      Completeness    75   100   100  
#> 6 C      Validity        25    60    32.2
```

</details>
