# Print Method for Argvet Validators

Print Method for Argvet Validators

## Usage

``` r
# S3 method for class 'Argvet'
print(x, ...)
```

## Arguments

- x:

  A validator function created by
  [`make_arg_validator()`](https://exceret.github.io/argvet/reference/make_arg_validator.md).

- ...:

  not used.

## Value

invisible(TRUE)

## Examples

``` r
v <- make_arg_validator({stopifnot(x = 1)})
print(v)
#> <Argvet>
#> Expression
#> {
#>     stopifnot(x = 1)
#> }
#> Writeback: TRUE
```
