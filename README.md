<!-- README.md is generated from README.qmd. Please edit that file -->

# argvet

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![CRAN
status](https://www.r-pkg.org/badges/version/argvet)](https://CRAN.R-project.org/package=argvet)
[![R-CMD-check](https://github.com/Exceret/argvet/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Exceret/argvet/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/Exceret/argvet/graph/badge.svg)](https://app.codecov.io/gh/Exceret/argvet)
<!-- badges: end -->

**argvet** lets you write an argument-checking block once and reuse it
in as many functions as you like. The block runs in the *calling
function’s* frame, so it sees the arguments exactly as the function
received them, and anything it normalises (trimming, coercing,
defaulting) is written straight back into that frame, so the function
body keeps using plain variables.

## Installation

You can install the development version of argvet from
[GitHub](https://github.com/) with:

``` r
if (!requireNamespace("pak")) {
  install.packages(
    "pak",
    repos = sprintf(
      "https://r-lib.github.io/p/pak/stable/%s/%s/%s",
      .Platform$pkgType,
      R.Version()$os,
      R.Version()$arch
    )
  )
}
pak::pak("Exceret/argvet")
```

## Example

With `argvet`, you can create a validator function and reuse it in
multiple functions. Here, we define a function needs a string `name` and
an integer `threads`:

``` r
library(argvet)

fit <- function(name, threads = 2) {
  # checks
  rlang::check_string(name)
  rlang::check_number_decimal(threads, lower = 1, upper = 64)
  if (!is.integer(threads)) {
    rlang::abort("`threads` must be an integer.")
  }

  # actual work
  message("Fitting model ", name, " with ", threads, " threads.")
}
fit("my_model", threads = 4L)
#> Fitting model my_model with 4 threads.
```

Usually if we want to reuse the same checks in multiple functions, a new
function is needed. As the number of checks grows, the arguments passing
between functions becomes tedious:

``` r
check_fit <- function(
  name,
  threads,
  arg_1,
  arg_2,
  arg_3,
  arg_4,
  ...
) {
  # checks
  rlang::check_dots_empty()
  rlang::check_string(name)
  rlang::check_number_decimal(arg_1)
  rlang::check_number_decimal(arg_2)
  rlang::check_number_decimal(arg_3)
  rlang::check_number_decimal(arg_4)
  rlang::check_number_decimal(threads, lower = 1, upper = 64)
  if (!is.integer(threads)) {
    rlang::abort("`threads` must be an integer.")
  }
}

fit_v2 <- function(
  name,
  threads = 2,
  arg_1,
  arg_2,
  arg_3,
  arg_4,
  ...
) {
  check_fit(name, threads, arg_1, arg_2, arg_3, arg_4, ...)
  # actual work
  message("Fitting model ", name, " with ", threads, " threads.")
}
fit_v2("my_model", threads = 4L, arg_1 = 1, arg_2 = 2, arg_3 = 3, arg_4 = 4)
#> Fitting model my_model with 4 threads.
```

With `argvet`, it is much easier to maintain:

``` r
check_fit <- make_arg_validator({
  # checks
  rlang::check_dots_empty()
  rlang::check_string(name)
  rlang::check_number_decimal(arg_1)
  rlang::check_number_decimal(arg_2)
  rlang::check_number_decimal(arg_3)
  rlang::check_number_decimal(arg_4)
  rlang::check_number_decimal(threads, lower = 1, upper = 64)
  if (!is.integer(threads)) {
    rlang::abort("`threads` must be an integer.")
  }
})

fit_v2 <- function(
  name,
  threads = 2,
  arg_1,
  arg_2,
  arg_3,
  arg_4,
  ...
) {
  check_fit()
  # actual work
  message("Fitting model ", name, " with ", threads, " threads.")
}
fit_v2("my_model", threads = 4L, arg_1 = 1, arg_2 = 2, arg_3 = 3, arg_4 = 4)
#> Fitting model my_model with 4 threads.
```

``` r
check_fit
# <Argvet>
# Expression
# {
#     rlang::check_dots_empty()
#     rlang::check_string(name)
#     rlang::check_number_decimal(arg_1)
#     rlang::check_number_decimal(arg_2)
#     rlang::check_number_decimal(arg_3)
#     rlang::check_number_decimal(arg_4)
#     rlang::check_number_decimal(threads, lower = 1, upper = 64)
#     if (!is.integer(threads)) {
#         rlang::abort("`threads` must be an integer.")
#     }
# }
# Writeback: TRUE
```

``` r
# This will fail because there is an extra argument.
fit_v2(
  "my_model",
  threads = 4L,
  arg_1 = 1,
  arg_2 = 2,
  arg_3 = 3,
  arg_4 = 4,
  extra_arg = 5
) |>
  try()
#> Error : `...` must be empty.
#> ✖ Problematic argument:
#> • extra_arg = 5
```

This container can be used in any other function as long as it has the
same arguments. No arguments need to be passed to the validator
function.

**Note**: A limitation of `argvet` is that `rlang::last_error()`,
`rlang::last_trace()` & `rlang::trace_back()` can’t be used in `argvet`
because it is not in the calling frame.

------------------------------------------------------------------------

### Other packages helps checking is compatible with `argvet`

Here are some examples using
[chk](https://github.com/poissonconsulting/chk) and
[checkmate](https://github.com/mllg/checkmate)

``` r
check_fit <- make_arg_validator({
  # checks
  chk::chk_integer(threads)
  chk::chk_string(name)
  checkmate::assert(
    checkmate::checkCount(arg_1),
    checkmate::checkCount(arg_2),
    checkmate::checkCount(arg_3),
    checkmate::checkCount(arg_4),
    combine = "and"
  )
})


fit_v2("my_model", threads = 4L, arg_1 = 1, arg_2 = 2, arg_3 = 3, arg_4 = 4)
#> Fitting model my_model with 4 threads.
```

``` r
fit_v2(
  "my_model",
  threads = 4,
  arg_1 = 1,
  arg_2 = 2,
  arg_3 = 3,
  arg_4 = 4
) |>
  try()
#> Error : `threads` must be integer.

fit_v2(
  "my_model",
  threads = 4L,
  arg_1 = 1.2, # Here is a decimal number
  arg_2 = 2,
  arg_3 = 3,
  arg_4 = 4
) |>
  try()
#> Error : Assertion on 'arg_1' failed: Must be of type 'count', not 'double'.
```

## Fast path

A scanner `expr_need_writback()` is used to check if a block needs to be
written back to the calling frame. If no writes are found, the fast path
can be used (with `writeback = FALSE`), otherwise a warning message will
be printed.

``` r
expr_need_writback(quote(x + y))
#> [1] FALSE
```

``` r
v <- make_arg_validator(
  x + y,
  writeback = FALSE
)
f <- \(x = 1, y = 2) {
  v()
  message("f() called, x + y = ", x + y)
}
f()
#> f() called, x + y = 3
```

``` r
expr_need_writback(quote(x <- as.numeric(x) * 2))
#> [1] TRUE
```

``` r
v <- make_arg_validator(
  x <- as.numeric(x) * 2,
  writeback = FALSE
)
#> Warning: ✖ The expression may write back to the caller's frame, so the fast path (`writeback = FALSE`) is disabled.
f <- \(x = 1) {
  v()
  message("f() called, x = ", x)
}
f() # x is multiplied by 2
#> f() called, x = 2
```

## Traceback

If you want to see the traceback, you can use `base::traceback()`, but
it will not show the argument validator function calling process. As far
as I know, [Ark](https://github.com/posit-dev/ark) can show the full
traceback, as shown below:

``` r
v <- make_arg_validator(
  rlang::check_bool(verbose),
  writeback = FALSE
)
f <- \(verbose = TRUE) {
  v()
  if (verbose) {
    cli::cli_alert_info("`verbose` is TRUE")
  }
}
f(1)
# Error in `f()`:
# ! `verbose` must be `TRUE` or `FALSE`, not the number 1.
#     ▆
#  1. └─global f(verbose = 1)
#  2.   ├─argvet (local) v()
#  3.   └─rlang::check_bool(verbose)
#  4.     └─rlang::stop_input_type(...)
#  5.       └─rlang::abort(message, ..., call = call, arg = arg)
```

## Deps

``` r
pak::local_deps_tree()
# local::. 0.0.2 [new][bld]
# └─rlang 1.3.0 [new][bld][cmp]

# Key:  [new] new | [bld] build | [cmp] compile
```

## License

Apache-2.0 © [Exceret](https://github.com/Exceret)
