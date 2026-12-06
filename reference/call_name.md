# Resolve the Function Name of a Call Head

`call_name()` is the static part of the writeback scan. It resolves the
head of an R call to the name of the function being invoked. A bare
symbol such as `f` resolves to `"f"`, and a namespaced head such as
`pkg::f` or `pkg:::f` resolves to `"f"`. Anything computed at run time
(for example `f()(x)` or a literal) has no static name and returns
`NULL`.

## Usage

``` r
call_name(head)
```

## Arguments

- head:

  A call head, usually `expr[[1L]]` for a call. Any other object is
  accepted and yields `NULL`.

## Value

A length-one character vector with the resolved function name, or `NULL`
when the head cannot be resolved statically.

## Details

The implementation is in C (`src/utils.c`) and is registered as a
`.Call` entry point in `src/init.c`; this R function is only a thin
wrapper.

## See also

[`expr_need_writback()`](https://exceret.github.io/argvet/reference/expr_need_writback.md),
which uses this helper while scanning an expression.

## Examples

``` r
call_name(quote(f))
#> [1] "f"
call_name(quote(base::assign))
#> [1] "assign"
call_name(quote(base:::internal))
#> [1] "internal"
# computed heads have no static name
call_name(quote(f()(x)))
#> NULL
```
