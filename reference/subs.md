# Always returns the outermost expression

Always returns the outermost expression

## Usage

``` r
subs(x, env, ...)
```

## Source

<https://stackoverflow.com/a/26558733>

## Arguments

- x:

  An expression from which to capture the outermost expression.

- env:

  The last environment in which to search `x`. Default is missing.

- ...:

  Currently not used.

## Value

The expression as written by the outermost caller.
