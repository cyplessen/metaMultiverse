# Safe wrapper for estimator functions

Provides consistent error handling across all estimators, returning a
standardized NA result when estimation fails.

## Usage

``` r
safe_call(expr, method_name = "unknown")
```

## Arguments

- expr:

  Expression to evaluate safely

- method_name:

  Character string identifying the method (for error messages)

## Value

Either the result of expr or universe_NA on error
