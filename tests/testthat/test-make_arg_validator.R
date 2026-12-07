test_that("make_arg_validator() returns a validator without evaluating expr", {
  validator <- make_arg_validator(stop("must not run at construction time"))

  expect_type(validator, "closure")
  expect_identical(names(formals(validator)), c("env", "n"))
  expect_s3_class(validator, "Argvet")
  expect_true(attr(validator, "writeback"))
})

test_that("a validator returns invisibly and leaves the caller's bindings alone", {
  validate <- make_arg_validator({})
  f <- function(x, y = 2) {
    tmp <- "a local temporary"
    before <- sort(ls())
    res <- withVisible(validate())
    list(
      visible = res$visible,
      value = res$value,
      before = before,
      x = x,
      y = y,
      tmp = tmp
    )
  }

  out <- f(1)

  expect_false(out$visible)
  expect_null(out$value)
  expect_identical(out$before, c("tmp", "x", "y"))
  expect_identical(out$x, 1)
  expect_identical(out$y, 2)
  expect_identical(out$tmp, "a local temporary")
})

test_that("hidden bindings are updated in the caller's frame", {
  validate <- make_arg_validator({
    .offset <- .offset + 1L
  })
  f <- function(x) {
    .offset <- 1L
    validate()
    list(x = x, offset = .offset)
  }

  out <- f(10)

  expect_identical(out$offset, 2L)
  expect_identical(out$x, 10)
})

test_that("lazy default arguments are forced exactly once", {
  calls <- 0L
  validate <- make_arg_validator({})
  f <- function(
    x = {
      calls <<- calls + 1L
      42
    }
  ) {
    validate()
    x
  }

  expect_identical(f(), 42)
  expect_identical(calls, 1L)
})

test_that("unmodified values keep their identity in the caller's frame", {
  validate <- make_arg_validator({})
  df <- data.frame(a = 1:2)
  fn <- function() 1
  env <- list2env(list(df = df, fn = fn))

  validate(env)

  expect_identical(env$df, df)
  expect_identical(env$fn, fn)
})

test_that("assignments in expr update the caller's bindings", {
  validate <- make_arg_validator({
    x <- x * 2
    y <- as.character(y)
  })
  f <- function(x, y) {
    validate()
    list(x = x, y = y)
  }

  expect_identical(f(3, 4), list(x = 6, y = "4"))
})

test_that("bindings created by expr are not copied into the caller", {
  validate <- make_arg_validator({
    span <- max(x) - min(x)
    x <- (x - min(x)) / span
  })
  f <- function(x) {
    validate()
    list(has_span = exists("span", inherits = FALSE), x = x)
  }

  out <- f(c(0, 5, 10))

  expect_false(out$has_span)
  expect_equal(out$x, c(0, 0.5, 1))
})

test_that("expr reads enclosing-scope objects without writing them", {
  offset <- 10
  validate <- make_arg_validator({
    x <- x + offset
  })
  f <- function(x) {
    validate()
    x
  }

  expect_identical(f(1), 11)
  expect_identical(offset, 10)
})

test_that("an explicit env is validated in place", {
  parent <- list2env(list(shared = 100))
  env <- new.env(parent = parent)
  env$x <- 1
  validate <- make_arg_validator({
    x <- x + shared
  })

  expect_null(validate(env))
  expect_identical(env$x, 101)
  expect_identical(parent$shared, 100)
})

test_that("an empty env is left untouched", {
  validate <- make_arg_validator({})
  env <- new.env(parent = baseenv())

  expect_null(validate(env))
  expect_length(ls(env, all.names = TRUE), 0)
})

test_that("env must be an environment", {
  validate <- make_arg_validator({})

  expect_error(validate(1), "'env' must be an environment.", fixed = TRUE)
  expect_error(
    validate(list(x = 1)),
    "'env' must be an environment.",
    fixed = TRUE
  )
})

test_that("a missing argument without a default raises R's canonical error", {
  validate <- make_arg_validator({})
  f <- function(x) {
    validate()
    x
  }

  expect_error(f(), 'argument "x" is missing, with no default', fixed = TRUE)
})

test_that("errors signalled by expr propagate with their class and message", {
  validate <- make_arg_validator({
    rlang::abort(
      "`n` must be numeric.",
      class = "argvet_bad_n",
      call = NULL
    )
  })
  f <- function(n) {
    validate()
    n
  }

  expect_error(f("a"), class = "argvet_bad_n")
  expect_error(f("a"), "`n` must be numeric.", fixed = TRUE)
})

test_that("plain base errors from expr are not wrapped", {
  validate <- make_arg_validator(stop("boom", call. = FALSE))
  f <- function(x) {
    validate()
    x
  }

  expect_error(f(1), "boom", fixed = TRUE)
})

test_that("one validator can be shared by several functions", {
  validate <- make_arg_validator({
    color <- match.arg(color, c("red", "green", "blue"))
    size <- max(size, 1)
  })
  draw <- function(x, color = "red", size = 0) {
    validate()
    list(x = x, color = color, size = size)
  }
  label <- function(color = "blue", size = 5) {
    validate()
    list(color = color, size = size)
  }

  expect_identical(
    draw(1, color = "green"),
    list(x = 1, color = "green", size = 1)
  )
  expect_identical(label(), list(color = "blue", size = 5))
})

test_that("coercions are available to the caller without unpacking a list", {
  validate <- make_arg_validator({
    numerator <- as.numeric(numerator)
    denominator <- as.numeric(denominator)
  })
  ratio <- function(numerator, denominator) {
    validate()
    numerator / denominator
  }

  expect_equal(ratio("3", 2), 1.5)
})

test_that("dots are forwarded to expr but never added to the caller", {
  validate <- make_arg_validator({
    rlang::check_dots_empty()
  })
  strict <- function(x, ...) {
    validate()
    x
  }

  expect_identical(strict(1), 1)
  expect_error(strict(1, 2), class = "rlib_error_dots_nonempty")
})

test_that("dots helpers see the caller's dots and can update bindings", {
  collect <- make_arg_validator({
    if (...length() != 2L) {
      rlang::abort("expected two dots", call = NULL)
    }
    x <- list(first = ..1, rest = list(...), total = ...length())
  })
  pick <- function(x, ...) {
    collect()
    x
  }

  expect_identical(
    pick(1, 2, 3),
    list(first = 2, rest = list(2, 3), total = 2L)
  )
  expect_error(pick(1, 2), "expected two dots", fixed = TRUE)
})

test_that("n selects the target frame and must be a positive scalar", {
  validate <- make_arg_validator({
    name <- trimws(name)
  })
  prepare <- function() validate(n = 2L)
  greet <- function(name) {
    prepare()
    name
  }
  bad <- function(n) validate(n = n)

  expect_identical(greet("  Ann "), "Ann")
  expect_error(bad(0), "`n` must be a single number >= 1.", fixed = TRUE)
  expect_error(bad(NA_real_), "`n` must be a single number >= 1.", fixed = TRUE)
  expect_error(bad(c(1, 2)), "`n` must be a single number >= 1.", fixed = TRUE)
})

test_that("the global environment warns before its bindings are modified", {
  assign("argvet_test_global", 1L, envir = globalenv())
  on.exit(rm(argvet_test_global, envir = globalenv()), add = TRUE)
  validate <- make_arg_validator({
    argvet_test_global <- argvet_test_global + 1L
  })

  expect_warning(
    validate(env = globalenv()),
    "The target frame is the global environment.",
    fixed = TRUE
  )
  expect_identical(get("argvet_test_global", envir = globalenv()), 2L)
})

test_that("the writeback scan is conservative", {
  expr_need_writeback <- argvet::expr_need_writback
  expect_false(expr_need_writeback(quote(x + y)))
  expect_false(expr_need_writeback(quote({
    if (!is.numeric(x)) {
      rlang::abort("bad")
    }
    rlang::check_dots_empty()
  })))

  expect_true(expr_need_writeback(quote(x <- x + 1)))
  expect_true(expr_need_writeback(quote({
    x <- x + 1
  })))
  expect_true(expr_need_writeback(quote(x <<- x + 1)))
  expect_true(expr_need_writeback(quote(x[1] <- 2)))
  expect_true(expr_need_writeback(quote(
    for (i in 1:3) {
      x
    }
  )))
  expect_true(expr_need_writeback(quote(assign("x", 1))))
  expect_true(expr_need_writeback(quote(base::assign("x", 1))))
  expect_true(expr_need_writeback(quote(list2env(list(x = 1)))))
  expect_true(expr_need_writeback(quote(eval(quote(x <- 1)))))
  expect_true(expr_need_writeback(quote(base::eval(quote(x <- 1)))))
  expect_true(expr_need_writeback(quote(rlang::eval_tidy(quote(x <- 1)))))
  expect_true(expr_need_writeback(quote(do.call(assign, list("x", 1)))))
})

test_that("the fast path validates in place without a child environment", {
  old <- options(argvet.check_writeback = TRUE)
  on.exit(options(old), add = TRUE)

  validate <- make_arg_validator({
    if (!is.numeric(x) || length(x) != 1L) {
      rlang::abort("x must be a single number", call = NULL)
    }
  })
  expect_false(attr(validate, "writeback"))
  f <- function(x, y = 2) {
    validate()
    x + y
  }

  expect_identical(f(1), 3)
  expect_error(f("a"), "x must be a single number", fixed = TRUE)
})

test_that("the fast path forwards dots", {
  old <- options(argvet.check_writeback = TRUE)
  on.exit(options(old), add = TRUE)

  validate <- make_arg_validator({
    rlang::check_dots_empty()
  })
  strict <- function(x, ...) {
    validate()
    x
  }

  expect_identical(strict(1), 1)
  expect_error(strict(1, 2), class = "rlib_error_dots_nonempty")
})

test_that("writeback expressions keep the safe path with the option on", {
  old <- options(argvet.check_writeback = TRUE)
  on.exit(options(old), add = TRUE)

  expect_warning(
    validate <- make_arg_validator({
      .offset <- .offset + 1L
    }),
    "fast path",
    fixed = TRUE
  )
  expect_true(attr(validate, "writeback"))
  f <- function(x) {
    .offset <- 1L
    validate()
    list(.offset = .offset, x = x)
  }

  expect_identical(f(10), list(.offset = 2L, x = 10))
})

test_that("writeback = FALSE warns and falls back when expr assigns", {
  expect_warning(
    make_arg_validator(
      {
        x <- x + 1
      },
      writeback = FALSE
    ),
    "fast path",
    fixed = TRUE
  )
})

test_that("the fast path really skips the child environment", {
  seen <- NULL
  probe <- function() {
    seen <<- parent.frame()
    NULL
  }

  old <- options(argvet.check_writeback = TRUE)
  on.exit(options(old), add = TRUE)

  fast <- make_arg_validator(probe())
  f <- function() {
    me <- environment()
    fast()
    identical(seen, me)
  }
  expect_true(f())

  options(argvet.check_writeback = FALSE)
  safe <- make_arg_validator(probe())
  g <- function() {
    me <- environment()
    safe()
    identical(seen, me)
  }
  expect_false(g())
})

test_that("print.Argvet() shows the expression and writeback setting", {
  validator <- make_arg_validator(x + 1)

  expect_message(print(validator), "Argvet")
  expect_message(print(validator), "Writeback:", fixed = TRUE)
})

test_that(".onLoad installs the writeback option default", {
  old <- options(argvet.check_writeback = NULL)
  on.exit(options(old), add = TRUE)

  argvet:::.onLoad(NULL, "argvet")

  expect_false(getOption("argvet.check_writeback"))
})
