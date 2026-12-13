# getVruleClasses

get the list of validation classes, ie classes extending
[vrule_abstract](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
super class, including classes eventually defined outside vrule. In case
the latter is on the search path, the list of validation classes will be
cached for optimized used by vrule encoder/decoder.

## Usage

``` r
getVruleClasses()
```

## Author

Emmanuel Blondel, <emmanuel.blondel1@gmail.com>

## Examples

``` r
  getVruleClasses()
#>  [1] "vrule_abstract_complex"    "vrule_abstract_simple"    
#>  [3] "vrule_character"           "vrule_codelist"           
#>  [5] "vrule_codelist_R"          "vrule_coordinates"        
#>  [7] "vrule_cross_column"        "vrule_datatype"           
#>  [9] "vrule_date"                "vrule_date_max"           
#> [11] "vrule_date_min"            "vrule_date_range"         
#> [13] "vrule_date_threshold"      "vrule_double"             
#> [15] "vrule_if"                  "vrule_integer"            
#> [17] "vrule_iso8601_minute"      "vrule_logical"            
#> [19] "vrule_mapping"             "vrule_max"                
#> [21] "vrule_min"                 "vrule_numeric"            
#> [23] "vrule_operator_and"        "vrule_operator_binary"    
#> [25] "vrule_operator_logical"    "vrule_operator_or"        
#> [27] "vrule_operator_relational" "vrule_range"              
#> [29] "vrule_raw_codelist"        "vrule_threshold"          
#> [31] "vrule_year"               
```
