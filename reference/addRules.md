# Add Rules to a Validation Rules List

Generic to add items to a S3 list or vector

## Usage

``` r
addRules(x, y, ruleset = "default")
```

## Arguments

- x:

  Named List or vector object to add to

- y:

  Named List or vector to append to x

- ruleset:

  Character Name of rule set to add the rules to in x. If not present,
  it will be created.

## See also

Other validation:
[`editRules()`](https://peernisse.github.io/edxtras/reference/editRules.md),
[`makeValidData()`](https://peernisse.github.io/edxtras/reference/makeValidData.md),
[`validRules()`](https://peernisse.github.io/edxtras/reference/validRules.md),
[`validateColumn()`](https://peernisse.github.io/edxtras/reference/validateColumn.md),
[`validateDF()`](https://peernisse.github.io/edxtras/reference/validateDF.md),
[`validateRows()`](https://peernisse.github.io/edxtras/reference/validateRows.md)

## Examples

``` r
# Add rule to default 
rulesObj <- validRules()
rulesObj <- rulesObj %>% 
    addRules(list('newrule' = function(x) x =='B'), ruleset = 'newRuleSet')
    
str(rulesObj)
#> List of 2
#>  $ default   :List of 33
#>   ..$ firstname        :function (x)  
#>   ..$ lastname         :function (x)  
#>   ..$ dob              :function (x)  
#>   ..$ street           :function (x)  
#>   ..$ city             :function (x)  
#>   ..$ state            :function (x)  
#>   ..$ zipcode          :function (x)  
#>   ..$ phone            :function (x)  
#>   ..$ race             :function (x)  
#>   ..$ ethnicity        :function (x)  
#>   ..$ gender           :function (x)  
#>   ..$ pregnancy        :function (x)  
#>   ..$ reportingagency  :function (x)  
#>   ..$ diagnosticstreet :function (x)  
#>   ..$ diagnosticcity   :function (x)  
#>   ..$ diagnosticstate  :function (x)  
#>   ..$ diagnosticzip    :function (x)  
#>   ..$ facility_street  :function (x)  
#>   ..$ facility_city    :function (x)  
#>   ..$ facility_state   :function (x)  
#>   ..$ facility_zip     :function (x)  
#>   ..$ clinician        :function (x)  
#>   ..$ clinicianphone   :function (x)  
#>   ..$ providerphone    :function (x)  
#>   ..$ visit_date       :function (x)  
#>   ..$ performinglab    :function (x)  
#>   ..$ testresult       :function (x)  
#>   ..$ datetested       :function (x)  
#>   ..$ collectiondate   :function (x)  
#>   ..$ datereported     :function (x)  
#>   ..$ localTestValid   :function (x)  
#>   ..$ clinicianfacility:function (x)  
#>   ..$ discharge_date   :function (x)  
#>  $ newRuleSet:List of 1
#>   ..$ newrule:function (x)  
#>  - attr(*, "class")= chr "validRules"
```
