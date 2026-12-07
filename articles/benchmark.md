# Performance Benchmark

``` r

library(argvet)
library(microbenchmark)
```

## Performance cost in argument passing:

``` r

check_fn <- make_arg_validator({
  if (!is.integer(x)) {
    stop("x must be integer")
  }
  if (!is.integer(y)) {
    stop("y must be integer")
  }
})

stats <- microbenchmark(
  argvet_included = {
    check_fn_inner <- make_arg_validator({
      if (!is.integer(x)) {
        stop("x must be integer")
      }
      if (!is.integer(y)) {
        stop("y must be integer")
      }
    })

    f <- function(x, y) {
      check_fn_inner()
      x + y
    }

    f(1L, 2L)
  },
  argvet_excluded = {
    f <- function(x, y) {
      check_fn()
      x + y
    }

    f(1L, 2L)
  },
  direct_check = {
    f <- function(x, y) {
      if (!is.integer(x)) {
        stop("x must be integer")
      }
      if (!is.integer(y)) {
        stop("y must be integer")
      }
      x + y
    }

    f(1L, 2L)
  }
)
print(stats)
#> Unit: nanoseconds
#>             expr  min     lq    mean median   uq   max neval
#>  argvet_included 4463 4600.5 4774.14   4671 4762 13037   100
#>  argvet_excluded 2276 2355.5 2581.91   2413 2458 17157   100
#>     direct_check  592  643.0  690.42    672  697  2229   100
```

``` r

ggplot2::autoplot(stats)
#> Warning: `aes_string()` was deprecated in ggplot2 3.0.0.
#> ℹ Please use tidy evaluation idioms with `aes()`.
#> ℹ See also `vignette("ggplot2-in-packages")` for more information.
#> ℹ The deprecated feature was likely used in the microbenchmark package.
#>   Please report the issue at
#>   <https://github.com/joshuaulrich/microbenchmark/issues/>.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
```

![](benchmark_files/figure-html/unnamed-chunk-2-1.png)

The cost of creating validator container can be negligible.

## Performance cost in heavy validation:

``` r

heavy_args <- list(
  name = "model_01",
  threads = 4L,
  seed = 42L,
  arg_1 = 1,
  arg_2 = 2,
  arg_3 = 3,
  arg_4 = 4,
  arg_5 = 5,
  lower = 0,
  upper = 10,
  tolerance = 0.5,
  verbose = TRUE
)

# Every candidate has exactly these 12 formals; only the body changes.
make_fit <- function(expr) {
  f <- function(
    name,
    threads,
    seed,
    arg_1,
    arg_2,
    arg_3,
    arg_4,
    arg_5,
    lower,
    upper,
    tolerance,
    verbose
  ) {
    NULL
  }
  body(f) <- expr
  f
}

# Compile one block of rules twice: into an argvet container, and into the
# body of a plain function. This keeps both arms perfectly comparable.
compile_rules <- function(rules) {
  block <- substitute(rules)
  validator <- eval(call("make_arg_validator", block))
  inline <- make_fit(as.call(c(
    list(as.name("{")),
    as.list(block)[-1L],
    list(quote(arg_1 + arg_2))
  )))
  list(validator = validator, inline = inline)
}

median_us <- function(mb) {
  s <- summary(mb)
  stats::setNames(s$median, as.character(s$expr))
}

bm_times <- 200L
```

The rule blocks. `base` uses hand-written tests, `chk` uses only `chk`,
`checkmate` uses only `checkmate` (in three different idioms), and
`mixed` combines the last two as shown in the README. All of them pass
for `heavy_args`, so no error path is being timed.

``` r

base_rules <- compile_rules({
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("name")
  }
  if (!nzchar(name)) {
    stop("name")
  }
  if (!is.integer(threads) || length(threads) != 1L || is.na(threads)) {
    stop("threads")
  }
  if (threads < 1L || threads > 64L) {
    stop("threads")
  }
  if (!is.integer(seed) || length(seed) != 1L || is.na(seed)) {
    stop("seed")
  }
  if (seed < 0L) {
    stop("seed")
  }
  for (v in list(arg_1, arg_2, arg_3, arg_4, arg_5)) {
    if (!is.numeric(v) || length(v) != 1L || is.na(v)) {
      stop("arg")
    }
    if (v < lower || v > upper) stop("arg")
  }
  if (!is.numeric(lower) || length(lower) != 1L || is.na(lower)) {
    stop("lower")
  }
  if (!is.numeric(upper) || length(upper) != 1L || is.na(upper)) {
    stop("upper")
  }
  if (lower >= upper) {
    stop("lower/upper")
  }
  if (!is.numeric(tolerance) || length(tolerance) != 1L || is.na(tolerance)) {
    stop("tolerance")
  }
  if (tolerance <= 0) {
    stop("tolerance")
  }
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    stop("verbose")
  }
  if (arg_1 + arg_2 + arg_3 + arg_4 + arg_5 > 10 * upper) stop("sum")
})

chk_rules <- compile_rules({
  chk::chk_string(name)
  chk::chk_integer(threads)
  chk::chk_gte(threads, 1L)
  chk::chk_lte(threads, 64L)
  chk::chk_whole_number(seed)
  chk::chk_gte(seed, 0L)
  for (v in list(arg_1, arg_2, arg_3, arg_4, arg_5)) {
    chk::chk_number(v)
    chk::chk_gte(v, lower)
    chk::chk_lte(v, upper)
  }
  chk::chk_number(lower)
  chk::chk_number(upper)
  chk::chk_number(tolerance)
  chk::chk_gt(tolerance, 0)
  chk::chk_flag(verbose)
})

cm_rules <- compile_rules({
  checkmate::assertString(name)
  checkmate::assertInt(threads)
  checkmate::assertInt(threads, lower = 1L)
  checkmate::assertInt(threads, upper = 64L)
  checkmate::assertCount(seed)
  for (v in list(arg_1, arg_2, arg_3, arg_4, arg_5)) {
    checkmate::assertNumber(v)
    checkmate::assertNumber(v, lower = lower)
    checkmate::assertNumber(v, upper = upper)
  }
  checkmate::assertNumber(lower)
  checkmate::assertNumber(upper)
  checkmate::assertNumber(tolerance)
  checkmate::assertNumber(tolerance, lower = 0)
  checkmate::assertFlag(verbose)
})

cm_assert_rules <- compile_rules({
  checkmate::assert(
    checkmate::checkString(name),
    checkmate::checkInt(threads),
    checkmate::checkInt(threads, lower = 1L),
    checkmate::checkInt(threads, upper = 64L),
    checkmate::checkCount(seed),
    checkmate::checkNumber(arg_1),
    checkmate::checkNumber(arg_1, lower = lower),
    checkmate::checkNumber(arg_1, upper = upper),
    checkmate::checkNumber(arg_2),
    checkmate::checkNumber(arg_2, lower = lower),
    checkmate::checkNumber(arg_2, upper = upper),
    checkmate::checkNumber(arg_3),
    checkmate::checkNumber(arg_3, lower = lower),
    checkmate::checkNumber(arg_3, upper = upper),
    checkmate::checkNumber(arg_4),
    checkmate::checkNumber(arg_4, lower = lower),
    checkmate::checkNumber(arg_4, upper = upper),
    checkmate::checkNumber(arg_5),
    checkmate::checkNumber(arg_5, lower = lower),
    checkmate::checkNumber(arg_5, upper = upper),
    checkmate::checkNumber(lower),
    checkmate::checkNumber(upper),
    checkmate::checkNumber(tolerance),
    checkmate::checkNumber(tolerance, lower = 0),
    checkmate::checkFlag(verbose),
    combine = "and"
  )
})

cm_qassert_rules <- compile_rules({
  checkmate::qassert(name, "s1")
  checkmate::qassert(threads, "i1")
  checkmate::qassert(threads, "i1[1,64]")
  checkmate::qassert(seed, "i1[0,Inf]")
  for (v in list(arg_1, arg_2, arg_3, arg_4, arg_5)) {
    checkmate::qassert(v, "n1")
    checkmate::qassert(v, "n1[0,10]")
  }
  checkmate::qassert(lower, "n1")
  checkmate::qassert(upper, "n1")
  checkmate::qassert(tolerance, "n1")
  checkmate::qassert(tolerance, "n1(0,Inf]")
  checkmate::qassert(verbose, "b1")
})

mixed_rules <- compile_rules({
  chk::chk_string(name)
  chk::chk_integer(threads)
  checkmate::assertCount(seed)
  for (v in list(arg_1, arg_2, arg_3, arg_4, arg_5)) {
    chk::chk_number(v)
    checkmate::assertNumber(v, lower = lower, upper = upper)
  }
  chk::chk_number(lower)
  chk::chk_number(upper)
  checkmate::assertNumber(tolerance, lower = 0)
  chk::chk_flag(verbose)
})
```

``` r

validate_base <- base_rules$validator
validate_chk <- chk_rules$validator
validate_checkmate <- cm_rules$validator
validate_mixed <- mixed_rules$validator

f_none <- make_fit(quote(arg_1 + arg_2))
f_base_inline <- base_rules$inline
f_chk_inline <- chk_rules$inline
f_checkmate_inline <- cm_rules$inline
f_checkmate_assert_inline <- cm_assert_rules$inline
f_checkmate_qassert_inline <- cm_qassert_rules$inline
f_mixed_inline <- mixed_rules$inline

f_base_container <- make_fit(quote({
  validate_base()
  arg_1 + arg_2
}))
f_chk_container <- make_fit(quote({
  validate_chk()
  arg_1 + arg_2
}))
f_checkmate_container <- make_fit(quote({
  validate_checkmate()
  arg_1 + arg_2
}))
f_mixed_container <- make_fit(quote({
  validate_mixed()
  arg_1 + arg_2
}))
```

A validator writes any normalised values straight back into the calling
frame, so the function body keeps using plain `arg_1`, `arg_2`. There is
no list to unpack.

### 1. Is the container overhead still visible?

``` r

mb_overhead <- microbenchmark(
  no_check = do.call(f_none, heavy_args),
  base_inline = do.call(f_base_inline, heavy_args),
  base_container = do.call(f_base_container, heavy_args),
  times = bm_times,
  unit = "us"
)
print(mb_overhead)
#> Unit: microseconds
#>            expr    min      lq     mean  median      uq       max neval
#>        no_check  1.802  2.0030  2.14845  2.0940  2.2280     4.246   200
#>     base_inline  5.094  5.3240 93.63439  5.4475  5.5905 17599.672   200
#>  base_container 12.403 12.7165 13.59368 12.8820 13.2160    33.184   200
ggplot2::autoplot(mb_overhead)
```

![](benchmark_files/figure-html/mb-overhead-1.png)

What the plot shows:

- `no_check` is the floor: a couple of microseconds for the function
  call and one addition. All other timings are validation.
- The gap between `base_inline` and `base_container` is the container’s
  *fixed* cost. It comes from listing the caller’s frame, forcing every
  promise, creating a child environment, re-binding all 12 arguments
  there, and scanning for changed bindings to write back into the
  caller. Crucially, it scales with the **number of bindings in the
  frame**, not with the number of assertions in the rule block.
- The rules here only check values, so nothing is written back. A
  validator that normalises a value writes it back in place, without
  building a result list or asking the caller to unpack one.
- The distributions are right-skewed with occasional GC/JIT outliers,
  which is why the median (not the mean) is the useful statistic, and
  why `autoplot()` is drawn on a log axis.
- With cheap hand-written
  [`is.numeric()`](https://rdrr.io/r/base/numeric.html) tests this fixed
  cost is a clearly visible fraction of a call – the container is not
  free. Whether it can be *ignored* depends on what the surrounding
  function does, which the next two benchmarks make concrete.

``` r

m <- median_us(mb_overhead)
delta <- m[["base_container"]] - m[["base_inline"]]
cat(sprintf(
  "no checks: %.2f us | inline: %.2f us | container: %.2f us\n",
  m[["no_check"]],
  m[["base_inline"]],
  m[["base_container"]]
))
#> no checks: 2.09 us | inline: 5.45 us | container: 12.88 us
cat(sprintf(
  "container - inline = %+.2f us (%+.1f%% of the inline median)\n",
  delta,
  100 * delta / m[["base_inline"]]
))
#> container - inline = +7.43 us (+136.5% of the inline median)
p <- wilcox.test(
  mb_overhead$time[mb_overhead$expr == "base_container"],
  mb_overhead$time[mb_overhead$expr == "base_inline"]
)$p.value
cat(sprintf("Wilcoxon rank-sum p = %.3g\n", p))
#> Wilcoxon rank-sum p = 0
```

A very small p-value here only means the difference is *statistically
detectable*: with 200 repetitions `microbenchmark` resolves
sub-microsecond shifts reliably. It does not mean the difference
matters. A few microseconds per call are negligible for a function that
allocates, reads data, or fits a model, but they are a real fraction of
a micro-function whose entire body is `arg_1 + arg_2`. Negligibility is
a decision about the surrounding workload, not about a hypothesis test.

### 2. `chk` on its own

``` r

mb_chk <- microbenchmark(
  base_inline = do.call(f_base_inline, heavy_args),
  chk_inline = do.call(f_chk_inline, heavy_args),
  chk_container = do.call(f_chk_container, heavy_args),
  times = bm_times,
  unit = "us"
)
print(mb_chk)
#> Unit: microseconds
#>           expr    min     lq      mean  median      uq      max neval
#>    base_inline  5.164  5.637  5.943135  5.8215  6.0380   15.720   200
#>     chk_inline 24.180 25.444 57.839455 26.0255 26.7605 3990.157   200
#>  chk_container 28.057 29.035 30.956410 29.8605 30.9840   51.201   200
ggplot2::autoplot(mb_chk)
```

![](benchmark_files/figure-html/mb-chk-1.png)

`chk` is used here completely independently – no `checkmate` call is
involved. The phenomena are:

- `chk_inline` is many times slower than `base_inline` even though both
  express ~25 rules. `chk::chk_*()` are thin R wrappers: each call
  performs a `::` namespace lookup, deparses the argument name for the
  error message, and then runs a base-R test. That per-assertion
  overhead is the price of consistent, informative errors, not an
  `argvet` cost. The `::` lookup is paid by **both** arms, so it does
  not bias the comparison.
- `chk_container - chk_inline` is, in microseconds, essentially the same
  fixed gap measured in benchmark 1: the container copies bindings and
  evaluates an expression; it does not inspect or wrap the functions
  called inside it. Because `chk_inline` is now much larger, the
  *relative* gap collapses. This is the sense in which the container
  overhead becomes negligible under heavy validation.
- All `chk` checks are read-only, so the validator leaves the caller’s
  bindings untouched; normalised values would be written back in place.

### 3. `checkmate` on its own

``` r

mb_checkmate <- microbenchmark(
  base_inline = do.call(f_base_inline, heavy_args),
  checkmate_inline = do.call(f_checkmate_inline, heavy_args),
  checkmate_assert = do.call(f_checkmate_assert_inline, heavy_args),
  checkmate_qassert = do.call(f_checkmate_qassert_inline, heavy_args),
  checkmate_container = do.call(f_checkmate_container, heavy_args),
  times = bm_times,
  unit = "us"
)
print(mb_checkmate)
#> Unit: microseconds
#>                 expr    min      lq       mean  median      uq      max neval
#>          base_inline  5.271  5.8975   6.776725  6.1970  6.7100   22.665   200
#>     checkmate_inline 49.694 51.9460  84.497000 54.8060 56.2025 3731.636   200
#>     checkmate_assert 76.333 79.7570 117.774865 84.1345 87.3345 6117.192   200
#>    checkmate_qassert 20.384 21.5530  62.241310 22.4555 23.2135 4777.923   200
#>  checkmate_container 52.770 56.8780  60.396410 58.8285 60.6155   90.004   200
ggplot2::autoplot(mb_checkmate)
```

![](benchmark_files/figure-html/mb-checkmate-1.png)

`checkmate` is likewise evaluated independently, in three idioms:

- `checkmate_inline`: ~25 separate `assert*()` calls. The actual
  type/range test is C code, but every call still has to match a long R
  formals list, so the R-level dispatch dominates for scalar arguments.
- `checkmate_assert`: `assert(..., combine = "and")` must evaluate
  **all** `check*()` expressions and collect their results before
  deciding. The extra allocations usually make it the slowest idiom here
  (all checks pass, so there is no early exit to compensate).
- `checkmate_qassert`: one compact rule string per argument, parsed and
  checked with very little R-level dispatch. It is normally the cheapest
  way to express simple scalar rules in `checkmate`.
- `checkmate_container`: the `assert*` rules moved into a validator. Its
  distance from `checkmate_inline` is again the container’s fixed
  overhead; there is no special interaction between `argvet` and
  `checkmate`.

Caveat: the three idioms do not express exactly the same rules, so read
their absolute positions as the cost of an *idiom*, not as a strict
ranking of the two packages.

### 4. All engines side by side

``` r

mb_engines <- microbenchmark(
  base_inline = do.call(f_base_inline, heavy_args),
  base_container = do.call(f_base_container, heavy_args),
  chk_inline = do.call(f_chk_inline, heavy_args),
  chk_container = do.call(f_chk_container, heavy_args),
  checkmate_inline = do.call(f_checkmate_inline, heavy_args),
  checkmate_container = do.call(f_checkmate_container, heavy_args),
  mixed_inline = do.call(f_mixed_inline, heavy_args),
  mixed_container = do.call(f_mixed_container, heavy_args),
  times = bm_times,
  unit = "us"
)
print(mb_engines)
#> Unit: microseconds
#>                 expr    min      lq      mean  median      uq      max neval
#>          base_inline  5.263  5.7805  6.222865  6.0510  6.3745   19.946   200
#>       base_container 12.899 13.5105 14.544810 13.8265 14.4480   33.907   200
#>           chk_inline 24.077 25.1850 26.749585 25.7155 26.6280   44.166   200
#>        chk_container 27.738 28.7510 30.567655 29.3395 30.3220   48.632   200
#>     checkmate_inline 49.680 51.1300 54.239900 52.0175 54.6440   97.066   200
#>  checkmate_container 52.645 54.2015 73.434970 55.2860 57.0165 3316.163   200
#>         mixed_inline 22.041 22.8700 39.241685 23.3425 24.0615 3071.723   200
#>      mixed_container 25.341 26.4775 27.787200 26.9430 27.6275   58.096   200
ggplot2::autoplot(mb_engines)
```

![](benchmark_files/figure-html/mb-engines-1.png)

``` r

m <- median_us(mb_engines)
engines <- c("base", "chk", "checkmate", "mixed")
inline <- unname(m[paste0(engines, "_inline")])
container <- unname(m[paste0(engines, "_container")])
delta <- container - inline
print(
  data.frame(
    engine = engines,
    inline_us = round(inline, 2),
    container_us = round(container, 2),
    delta_us = round(delta, 2),
    delta_pct = round(100 * delta / inline, 1)
  ),
  row.names = FALSE
)
#>     engine inline_us container_us delta_us delta_pct
#>       base      6.05        13.83     7.78     128.5
#>        chk     25.72        29.34     3.62      14.1
#>  checkmate     52.02        55.29     3.27       6.3
#>      mixed     23.34        26.94     3.60      15.4
```

Two patterns appear in the last plot. The **engine** sets the vertical
position (bare [`is.numeric()`](https://rdrr.io/r/base/numeric.html) is
cheap; dozens of `::`-qualified assertions are expensive), while every
inline/container pair is separated by an almost constant *additive*
offset. The table makes this explicit: `delta_us` should be similar
across the four engines, whereas `delta_pct` shrinks as the validation
gets heavier. In other words, the container does not multiply the cost
of validation – it adds a small constant proportional to the number of
arguments in the caller’s frame.

So the answer to the original question is conditional but useful: for a
many-argument function with genuinely heavy validation, the container’s
relative cost is small (a few microseconds and a low percentage) and can
be ignored, especially once the function does real work. For a tiny
function with only two cheap checks, the same absolute cost is
measurable and may be worth avoiding. Sharing one validator across many
functions is therefore a sound default; inlining checks remains the
right choice only for extremely hot inner loops. Absolute numbers depend
on the machine, so re-knit this vignette to reproduce them on your own
platform.
