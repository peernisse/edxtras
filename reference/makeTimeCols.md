# Insert year, month, week columns based on an index date column

Adds year month week columns to a dataframe based on an index date
column

## Usage

``` r
makeTimeCols(df, index_col, date_format = "%Y-%m-%d")
```

## Arguments

- df:

  The dataframe to modify

- index_col:

  Date The column with dates to index from. If character will be coerced
  to Date

- date_format:

  Character format argument to as.Date() see ?as.Date
