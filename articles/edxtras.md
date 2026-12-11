# edxtras

## Get Started

[Browse `edxtras` source code](https://github.com/peernisse/edxtras)

``` r

library(edxtras)
```

## Example use case

Data are provided to you regularly from multiple sources in tabular
format. The data are required to contain certain columns and those
columns should be complete and comply with certain rules for quality
control. You need to track and report the quality of the data delivered
from each source.

### Create demonstration data

Let’s create two datasets to demonstrate using `edxtras` to accomplish
this.

#### Dataset 1

``` r

df1 <- edxtras::zipcodeDB[, c('zipcode', 'lat', 'lng', 'post_office_city', 'state')]
str(df1)
#> 'data.frame':    41877 obs. of  5 variables:
#>  $ zipcode         : chr  "35004" "35005" "35006" "35007" ...
#>  $ lat             : num  33.6 33.6 33.4 33.2 32.9 ...
#>  $ lng             : num  -86.5 -87 -87.2 -86.8 -85.9 ...
#>  $ post_office_city: chr  "Moody, AL" "Adamsville, AL" "Adger, AL" "Alabaster, AL" ...
#>  $ state           : chr  "AL" "AL" "AL" "AL" ...
```

#### Dataset 2

``` r

set.seed(42)
sampleDates <- seq.Date(as.Date('2020-01-01'), as.Date(Sys.Date() + 100), 'day')

df2 <- data.frame(
    'reporter' = sample(c('Rep A', 'Rep B', 'Rep C'), 3000, replace = TRUE),
    'description' = sample(
        c('short description', 'a slightly longer description', NA), 3000, replace = TRUE
    ),
    'date' = sample(as.character(sampleDates), 3000, replace = TRUE),
    'values' = sample(-100:1000, 3000, replace = TRUE)
)
str(df2)
#> 'data.frame':    3000 obs. of  4 variables:
#>  $ reporter   : chr  "Rep A" "Rep A" "Rep A" "Rep A" ...
#>  $ description: chr  NA "a slightly longer description" "a slightly longer description" "short description" ...
#>  $ date       : chr  "2020-01-18" "2025-05-04" "2022-11-19" "2020-06-15" ...
#>  $ values     : int  686 478 450 643 769 387 699 259 662 980 ...
```

### Hypothetical validation requirements

**Dataset 1**

- zipcodes not empty and exactly 5 characters
- lattitudes not empty and are positive
- longitudes not empty and are negative
- post office city not empty and of the form “City, ST”
- State abbreviation not empty and exactly 2 characters

**Dataset 2**

- Description is not empty and is alpha-numeric
- Date is not in the future
- Values are positive

### Create list of validation functions for each dataset

The key element for using the `edxtras` package is the `validRules` S3
class. It creates a named list of class `validRules` where you will
create custom validation functions for your data and use case.
Validation rules should:

- Return TRUE/FALSE
- Be named in the list as to correspond to vector or column names the
  rule is designed to validate

### Create rules for validation requirements

Let’s use
[`validRules()`](https://peernisse.github.io/edxtras/reference/validRules.md)
to create the validation functions for the datasets We want to define
the logic that will be applied to each element in a dataframe column and
return TRUE or FALSE whether the value passes the rule.

**Dataset 1** We construct a named list of validation functions. The
names of the functions correspond to column names in `df1`.

``` r

# Create named list of functions that check the requirements 

df1Rules <- list(
    'zipcode' = function(x) !is.na(x) & nchar(x) == 5,
    'lat' = function(x) !is.na(x) & x > 0,
    'lng' = function(x) !is.na(x) & x < 0,
    'post_office_city' = function(x) !is.na(x) & grepl('^[A-Za-z]+,[ ]?[A-Za-z]+{2,}$', x),
    'state' = function(x) !is.na(x) & nchar(x) == 2
)

# Add the `df1Rules` list as a ruleset named "df1Rules" to a new validRules() object

projectValidationRules <- validRules(df1Rules, ruleset = 'df1Rules')
projectValidationRules
#> # A tibble: 5 × 3
#>   Ruleset  Name             Rule                                                
#>   <chr>    <chr>            <chr>                                               
#> 1 df1Rules zipcode          "function (x) \n!is.na(x) & nchar(x) == 5"          
#> 2 df1Rules lat              "function (x) \n!is.na(x) & x > 0"                  
#> 3 df1Rules lng              "function (x) \n!is.na(x) & x < 0"                  
#> 4 df1Rules post_office_city "function (x) \n!is.na(x) & grepl(\"^[A-Za-z]+,[ ]?…
#> 5 df1Rules state            "function (x) \n!is.na(x) & nchar(x) == 2"
```

**Dataset 2** We construct a named list of validation functions. The
names of the functions correspond to column names in `df2`. We use
[`addRules()`](https://peernisse.github.io/edxtras/reference/addRules.md)
to add another group of rules (ruleset) in the `projectValidationRules`
object.

``` r


# Create named list of functions that check the requirements 

df2Rules <- list(
    'description' = function(x) !is.na(x) & x != "" & grepl('^[A-Za-z]', x),
    'date' = function(x) as.Date(x) <= Sys.Date(),
    'values' = function(x) x >= 0
)

# Add the `df2Rules` list as a ruleset named "df2Rules" to `projectValidationRules`

projectValidationRules <- projectValidationRules %>% 
    addRules(., df2Rules, 'df2Rules')
projectValidationRules
#> # A tibble: 8 × 3
#>   Ruleset  Name             Rule                                                
#>   <chr>    <chr>            <chr>                                               
#> 1 df1Rules zipcode          "function (x) \n!is.na(x) & nchar(x) == 5"          
#> 2 df1Rules lat              "function (x) \n!is.na(x) & x > 0"                  
#> 3 df1Rules lng              "function (x) \n!is.na(x) & x < 0"                  
#> 4 df1Rules post_office_city "function (x) \n!is.na(x) & grepl(\"^[A-Za-z]+,[ ]?…
#> 5 df1Rules state            "function (x) \n!is.na(x) & nchar(x) == 2"          
#> 6 df2Rules description      "function (x) \n!is.na(x) & x != \"\" & grepl(\"^[A…
#> 7 df2Rules date             "function (x) \nas.Date(x) <= Sys.Date()"           
#> 8 df2Rules values           "function (x) \nx >= 0"
```

### Apply validation rules to the data

Let’s use
[`validateDF()`](https://peernisse.github.io/edxtras/reference/validateDF.md)
to summarize percent of values in each column passing validation.

``` r

# Validate df1 - returns percent valid

scoreDF1 <- validateDF(df1, projectValidationRules, 'df1Rules')
scoreDF1
#> # A tibble: 1 × 5
#>   zipcode   lat   lng post_office_city state
#>     <dbl> <dbl> <dbl>            <dbl> <dbl>
#> 1     100  79.1    79             60.4   100

# Validate df2 - returns percent valid

scoreDF2 <- validateDF(df2, projectValidationRules, 'df2Rules')
scoreDF2
#> # A tibble: 1 × 4
#>   reporter description  date values
#>      <dbl>       <dbl> <dbl>  <dbl>
#> 1       NA        67.7  96.4   90.3
```

### Summarize validity and completeness

Let’s use
[`makeValidData()`](https://peernisse.github.io/edxtras/reference/makeValidData.md)
to evaluate percent completeness and validity for a specific group.

``` r

# Evaluate percent completeness (not empty) and validity (passes column rule) 
# by a grouping column (e.g., state) and filter value (e.g., TX)

makeValidData(df1, 
    indexCol = 'state', 
    filtRep = 'TX', 
    rulesObj = projectValidationRules, 
    ruleset = 'df1Rules'
)
#> # A tibble: 2 × 6
#>   state metric       zipcode   lat   lng post_office_city
#>   <fct> <chr>          <dbl> <dbl> <dbl>            <dbl>
#> 1 TX    Completeness     100  72.8  72.8             72.8
#> 2 TX    Validity         100  72.8  72.8             57.5

makeValidData(df2, 
    indexCol = 'reporter', 
    filtRep = 'Rep A', 
    rulesObj = projectValidationRules, 
    ruleset = 'df2Rules'
)
#> # A tibble: 2 × 5
#>   reporter metric       description  date values
#>   <fct>    <chr>              <dbl> <dbl>  <dbl>
#> 1 Rep A    Completeness        67.2 100    100  
#> 2 Rep A    Validity            67.2  96.8   90.8
```

Let’s use
[`makeValidData()`](https://peernisse.github.io/edxtras/reference/makeValidData.md)
and
[`purrr::map_df()`](https://purrr.tidyverse.org/reference/map_dfr.html)
to summarize percent completeness and validity for all groups.

``` r

# Use `purrr::map_df()` to summarize by the groups

states <- sort(unique(df1$state))
purrr::map_df(states, ~ 
    makeValidData(df1, 
        indexCol = 'state', 
        filtRep = .x, 
        rulesObj = projectValidationRules, 
        ruleset = 'df1Rules'
    )           
)
#> # A tibble: 104 × 6
#>    state metric       zipcode   lat   lng post_office_city
#>    <fct> <chr>          <dbl> <dbl> <dbl>            <dbl>
#>  1 AK    Completeness     100  86.9  86.9             86.9
#>  2 AK    Validity         100  86.9  86.5             62.4
#>  3 AL    Completeness     100  76.5  76.5             76.5
#>  4 AL    Validity         100  76.5  76.5             65.1
#>  5 AR    Completeness     100  83.2  83.2             83.2
#>  6 AR    Validity         100  83.2  83.2             64.4
#>  7 AZ    Completeness     100  71.3  71.3             71.3
#>  8 AZ    Validity         100  71.3  71.3             55.1
#>  9 CA    Completeness     100  66.4  66.4             66.4
#> 10 CA    Validity         100  66.4  66.4             38.2
#> # ℹ 94 more rows

reps <- sort(unique(df2$reporter))
purrr::map_df(reps, ~ 
    makeValidData(df2, 
        indexCol = 'reporter', 
        filtRep = .x, 
        rulesObj = projectValidationRules, 
        ruleset = 'df2Rules'
    )           
)
#> # A tibble: 6 × 5
#>   reporter metric       description  date values
#>   <fct>    <chr>              <dbl> <dbl>  <dbl>
#> 1 Rep A    Completeness        67.2 100    100  
#> 2 Rep A    Validity            67.2  96.8   90.8
#> 3 Rep B    Completeness        69.7 100    100  
#> 4 Rep B    Validity            69.7  96.2   89.7
#> 5 Rep C    Completeness        66.3 100    100  
#> 6 Rep C    Validity            66.3  96.3   90.2
```
