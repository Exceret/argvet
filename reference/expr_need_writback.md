# Detect Whether an Expression May Write Back

`expr_need_writback()` performs a conservative, purely syntactic scan of
an unevaluated expression. It returns `TRUE` when the expression
contains a call that can mutate the frame it runs in, or a call that can
hide such a mutation ([`eval()`](https://rdrr.io/r/base/eval.html),
[`do.call()`](https://rdrr.io/r/base/do.call.html),
[`assign()`](https://rdrr.io/r/base/assign.html),
[`list2env()`](https://rdrr.io/r/base/list2env.html) and friends).
[`make_arg_validator()`](https://exceret.github.io/argvet/reference/make_arg_validator.md)
uses the result to decide whether the fast, no-child-environment path is
safe.

## Usage

``` r
expr_need_writback(expr)
```

## Arguments

- expr:

  An unevaluated R expression, normally the result of
  [`substitute()`](https://rdrr.io/r/base/substitute.html).

## Value

A length-one logical vector: `TRUE` when `expr` may write back and the
safe path must be used, `FALSE` when it is read-only within the
expression itself.

## Details

The scan intentionally over-approximates: an assignment inside
[`quote()`](https://rdrr.io/r/base/substitute.html) or inside a nested
`function()` still returns `TRUE`. A false positive only costs
performance, whereas a false negative could let the fast path modify the
caller's frame. The C implementation lives in `src/utils.c` and is
registered in `src/init.c`.

## See also

[`call_name()`](https://exceret.github.io/argvet/reference/call_name.md),
[`WRITEBACK_OPS`](https://exceret.github.io/argvet/reference/WRITEBACK_OPS.md)

## Examples

``` r
expr_need_writback(quote(x + y))
#> [1] FALSE
expr_need_writback(quote(x <- as.numeric(x)))
#> [1] TRUE
expr_need_writback(quote(base::assign("x", 1)))
#> [1] TRUE
```
