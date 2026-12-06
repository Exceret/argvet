test_that("call_name() resolves symbols and namespaced calls", {
  expect_identical(call_name(quote(f)), "f")
  expect_identical(call_name(quote(base::assign)), "assign")
  expect_identical(call_name(quote(base:::internal)), "internal")

  expect_null(call_name(quote(f())))
  expect_null(call_name(1L))
  expect_null(call_name(NULL))
})

test_that("expr_need_writback() covers every WRITEBACK_OPS entry", {
  for (op in WRITEBACK_OPS) {
    call <- as.call(list(as.name(op), 1))
    expect_true(expr_need_writback(call), info = op)
  }

  expect_false(expr_need_writback(quote(x + y)))
  expect_false(expr_need_writback(quote(base::is.numeric(x))))
})

test_that("expr_need_writback() walks calls, pairlists, expressions and lists", {
  expect_true(expr_need_writback(quote(if (x) y <- 1)))
  expect_true(expr_need_writback(quote(f()(x <- 1))))
  expect_true(expr_need_writback(pairlist(a = quote(x <- 1))))
  expect_true(expr_need_writback(expression(quote(x <- 1))))
  expect_true(expr_need_writback(list(quote(x <- 1))))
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
