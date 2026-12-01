# Find cities by string patterns

Find cities by string patterns

## Usage

``` r
find_city(patterns, when = NULL)
```

## Arguments

- patterns:

  Patterns to look for. If multiple patterns are given, find the cities
  that match all patterns.

- when:

  A `character` (year, month, and day components) or date-time object.

## Value

A `jpcity_city` object.
