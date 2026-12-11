# Apply validation rule from a list of rules to a column based on column name

Runs validation rules on specified column of a dataframe df by column
name. Returns NA if no validation rule exists

## Usage

``` r
validateColumn(df, col, rulesObj = NULL, ruleset = "default")
```

## Arguments

- df:

  A dataframe whose column values are subjected to validation rules via
  switch()

- col:

  The name of the column to validate

- rulesObj:

  List Named list of validation functions

- ruleset:

  Character Grouping name of custom ruleset.

## Value

Numeric value percent of column values passing validation rule from
validRules()

## See also

Other validation:
[`addRules()`](https://peernisse.github.io/edxtras/reference/addRules.md),
[`editRules()`](https://peernisse.github.io/edxtras/reference/editRules.md),
[`makeValidData()`](https://peernisse.github.io/edxtras/reference/makeValidData.md),
[`validRules()`](https://peernisse.github.io/edxtras/reference/validRules.md),
[`validateDF()`](https://peernisse.github.io/edxtras/reference/validateDF.md),
[`validateRows()`](https://peernisse.github.io/edxtras/reference/validateRows.md)

## Examples

``` r
df <- data.frame('lastname' = c('AAA','BBB','CCC'), 'gender' = c('Male','Female','M A L E'))
validateColumn(df, 'lastname')
#> [1] 100
validateColumn(df, 'gender')
#> [1] 66.7

rulesObj <- validRules()
rulesObj <- rulesObj %>% addRules(list('norule' = function(x) x =='B'))
validateDF(df, rulesObj = rulesObj)
#> # A tibble: 1 × 2
#>   lastname gender
#>      <dbl>  <dbl>
#> 1      100   66.7
```
