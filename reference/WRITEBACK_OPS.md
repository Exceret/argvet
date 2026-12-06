# Calls That May Write Back to the Evaluation Frame

A character vector of call names that the writeback scan treats as
potentially mutating, or as able to hide a mutation from a syntactic
scan. Anything absent from this vector is treated as read-only *within
the expression itself*. The same table is compiled into `src/utils.c`;
the two copies must stay in sync.

## Usage

``` r
WRITEBACK_OPS
```

## Format

A character vector of call names.

## See also

[`expr_need_writback()`](https://exceret.github.io/argvet/reference/expr_need_writback.md)

## Examples

``` r
WRITEBACK_OPS
#>  [1] "<-"                "="                 "<<-"              
#>  [4] "->"                "->>"               ":="               
#>  [7] "assign"            "rm"                "remove"           
#> [10] "list2env"          "delayedAssign"     "makeActiveBinding"
#> [13] "lockBinding"       "unlockBinding"     "environment<-"    
#> [16] "parent.env<-"      "attach"            "detach"           
#> [19] "eval"              "evalq"             "eval.parent"      
#> [22] "eval_tidy"         "eval_bare"         "inject"           
#> [25] "exec"              "do.call"           "parse"            
#> [28] "source"            "sys.source"        "local"            
#> [31] "get"               "get0"              "match.fun"        
#> [34] "for"              
```
