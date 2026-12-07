# Changelog

## argvet 0.0.2

- **Breaking change:** a validator now writes changed values directly
  back into the calling frame and returns `invisible(NULL)` instead of a
  named list. Callers no longer unpack a result (`args <- validate_x()`
  or `list2env(validate_x(), envir = environment())`); after
  `validate_x()` they keep using plain `x`, `color`, etc. Variables
  created inside the rule block are still not added to the caller’s
  frame.
- Validators now have class `Argvet` and take `env` and `n`, so `n = 2L`
  targets a frame higher up the call stack. An explicit `env` is
  validated in place; targeting the global environment warns before its
  bindings are modified.
- Added
  [`print.Argvet()`](https://exceret.github.io/argvet/reference/print.Argvet.md)
  for displaying a validator’s expression and writeback mode.
- Added
  [`expr_need_writback()`](https://exceret.github.io/argvet/reference/expr_need_writback.md)
  and
  [`call_name()`](https://exceret.github.io/argvet/reference/call_name.md).
  With `writeback = FALSE` or `options(argvet.check_writeback = TRUE)`,
  a rule block is scanned at construction: read-only blocks take a fast
  path evaluated directly in the target frame, while blocks that may
  write back keep the safe path and warn.
- The C backend uses the R 4.6 environment API while remaining
  compatible with older R versions.
- Updated the README, package documentation and benchmark vignette for
  the in-place API.

## argvet 0.0.1

- Initial experimental release.
- [`make_arg_validator()`](https://exceret.github.io/argvet/reference/make_arg_validator.md)
  creates reusable validators from an unevaluated block of rules. Called
  inside a function, a validator captures that frame’s arguments and
  locals, evaluates the rules in a child environment with `...`
  forwarded, and returns the possibly checked or coerced values as a
  named list.
- Ships the C-backed validator engine, a `benchmark` vignette comparing
  validation overhead with hand-written checks, `chk` and `checkmate`,
  and a testthat suite.
