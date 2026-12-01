# Changelog

## jpcity (development version)

- Updated the maintainer email address to <dev@uchidamizuki.com>.

## jpcity 0.3.0

CRAN release: 2024-10-04

- Change internal representation of `jpcity_city` object to not use
  `NA`. This allows `tidyr::drop_na()`
  ([`vctrs::vec_detect_complete()`](https://vctrs.r-lib.org/reference/vec_detect_complete.html))
  to work correctly.
- Add
  [`is_city_desig()`](https://uchidamizuki.github.io/jpcity/reference/is_city_desig.md)
  to check if a city is a designated city.

## jpcity 0.2.1

CRAN release: 2024-05-26

- Fix bug for raw data of Kamikuishiki Village that occurred in version
  0.2.0.
- Add tests for Kamikuishiki Village and Hamamatsu City.

## jpcity 0.2.0

CRAN release: 2024-05-25

- Add
  [`city_to_pref()`](https://uchidamizuki.github.io/jpcity/reference/city_to_pref.md),
  [`city_data()`](https://uchidamizuki.github.io/jpcity/reference/city_data.md)
  and
  [`pref_data()`](https://uchidamizuki.github.io/jpcity/reference/pref_data.md).
- Delete deprecated function `as_pref()` and deprecated arguments.
- Support for Hamamatsu City ward reorganization (2024-01-01).

## jpcity 0.1.1

CRAN release: 2023-04-26

- Fix bugs of raw data and add tests.
- Speed up `vec_restore.jpcity_city()`.
- Update raw data.

## jpcity 0.1.0

CRAN release: 2023-04-11

- Added a `NEWS.md` file to track changes to the package.
