# Reusable Argument Validators Evaluated in the Caller's Frame

Builds validator functions from a block of code. When called, a
validator collects the arguments and local variables of the calling
function, evaluates the block in a child environment, and returns the
possibly normalised values as a named list. Validation logic can be
defined once and shared across many functions.

## License

Apache License (\>= 2)

## See also

Useful links:

- <https://exceret.github.io/argvet/>

- Report bugs at <https://github.com/Exceret/argvet/issues>

## Author

**Maintainer**: Yuxi Yang <15364051195@163.com>

Authors:

- Yuxi Yang <15364051195@163.com>
