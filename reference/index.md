# Package index

## Argument validators

Build a reusable validator from a block of validation code.

- [`make_arg_validator()`](https://exceret.github.io/argvet/reference/make_arg_validator.md)
  : Create a Function that Validates and Transforms Caller Arguments

## Writeback helpers

Inspect whether an expression may modify the frame it runs in.

- [`expr_need_writback()`](https://exceret.github.io/argvet/reference/expr_need_writback.md)
  : Detect Whether an Expression May Write Back
- [`call_name()`](https://exceret.github.io/argvet/reference/call_name.md)
  : Resolve the Function Name of a Call Head
- [`WRITEBACK_OPS`](https://exceret.github.io/argvet/reference/WRITEBACK_OPS.md)
  : Calls That May Write Back to the Evaluation Frame
